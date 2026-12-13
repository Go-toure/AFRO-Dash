#!/usr/bin/env python3
"""Assistant core: a language model that answers questions on the SIA data ONLY through the catalogue engine (native tool calling).   Author: Gorgui Ba Toure

The model never sees a record and never writes code: it chooses a tool (list_datasets, describe_data, query_data), the engine (tools/catalog_engine.py) runs a fixed metric of
catalog/engine_spec.json, and the model words the answer with the unit, period and warnings of the result. The rules are catalog/ASK_RULES.md.
Needs: pip install anthropic   and the environment variable ANTHROPIC_API_KEY (never in a file of a repository); model name in SIA_CHAT_MODEL.
Used by chat_app/app.py (Shiny for Python page) and tools/run_assistant_eval.py (the 78 questions, graded by tools/grade_assistant.py).
"""
import copy, json, os, pathlib, re, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from catalog_engine import Engine, EngineError, HERE  # noqa: E402  (HERE: the folder that holds catalog/, in the agent repository or in AFRO-Dash/assistant_py)

# claude-sonnet-4-5 was retired on 30 Nov 2026 (the API answers 404 not_found); the replacement named on the model deprecations page is claude-sonnet-5-5. Change the model with SIA_CHAT_MODEL, no code edit.
DEFAULT_MODEL = os.environ.get("SIA_CHAT_MODEL", "claude-sonnet-5-5")
MAX_TABLE_ROWS = 60
# tried in this order when the model asked for is retired or unknown (HTTP 404 not_found on the model): the first that answers is kept for the session
FALLBACK_MODELS = ["claude-sonnet-5-5", "claude-sonnet-5", "claude-sonnet-4-6", "claude-opus-5-5", "claude-haiku-5-5"]

FILTER_PROPS = {
    "country": {"type": "string", "description": "country name as in the data, any case (for example Nigeria)"},
    "year": {"type": "integer"},
    "vaccine": {"type": "string", "description": "vaccine type, for example nOPV2, bOPV, 'nOPV2 & bOPV'"},
    "status": {"type": "string", "description": "LQAS lot status: Pass or Fail"},
    "performance": {"type": "string", "description": "LQAS performance class, for example 'very poor'"},
    "block": {"type": "string", "description": "AFRO block (WA, LCB, ESA, DRC, CA)"},
    "level": {"type": "string", "description": "report level (Form A, preparedness, social mobilization): National, Regional, District, Facility, STATE, LGA, WARD"},
}
TOOLS = [
    {"name": "list_datasets", "description": "List the datasets (and the raw forms) with their dimensions and metrics. Call it when you do not know which dataset or metric answers the question.",
     "input_schema": {"type": "object", "properties": {}}},
    {"name": "describe_data", "description": "Meaning of one dataset: what a row is, its dimensions, every metric with unit, definition and formula, and the caveats. Call it before choosing a metric you are not sure about.",
     "input_schema": {"type": "object", "properties": {"dataset": {"type": "string"}}, "required": ["dataset"]}},
    {"name": "query_data", "description": "Run ONE catalogue metric on a dataset, with filters and an optional grouping. Returns the value or a table with unit, definition, formula, period, rows used and warnings. Never invent a metric: use only the metrics of describe_data.",
     "input_schema": {"type": "object", "properties": {
         "dataset": {"type": "string"}, "metric": {"type": "string"},
         "by": {"type": "string", "description": "dimension to group by (country, year, month, vaccine, block, level, ...)"},
         **FILTER_PROPS,
         "filters": {"type": "object", "description": "other dimension filters as {dimension: value or list}, for example {\"team_type\": \"H2H\", \"month\": \"2026-06\"}"},
         "months": {"type": "array", "items": {"type": "string"}, "description": "month numbers (1-12) or YYYY-MM"},
         "params": {"type": "object", "description": "metric parameters, for example {\"indicator\": \"ind_house_marked\"} or {\"column\": \"states\"}"},
         "latest_round": {"type": "boolean", "description": "LQAS, admin, IM: keep only the most recent round of the selection (the latest campaign round surveyed, found by date). Use it for 'the last / latest / most recent round'; NEVER pick a round by its label (RND1, RND3...), labels repeat across campaigns and years"},
         "latest_only": {"type": "boolean", "description": "Form A and preparedness: true (default) keeps the latest report of each place and round; false keeps all reports"},
         "complete_lots_only": {"type": "boolean", "description": "LQAS reasons: true (default) over complete lots of 60 children"},
         "min_n": {"type": "integer", "description": "with by: drop groups with fewer rows"}, "top_n": {"type": "integer"}},
         "required": ["dataset", "metric"]}},
]
def build_tools(engine):
    """The tool list with the dataset and metric names of the engine as enums: a model cannot invent a metric."""
    tools = copy.deepcopy(TOOLS)
    ds = [d["dataset"] for d in engine.datasets()]
    metrics = sorted({m for d in engine.datasets() for m in d["metrics"]})
    for tl in tools:
        pr = tl["input_schema"]["properties"]
        if "dataset" in pr:
            pr["dataset"]["enum"] = ds
        if "metric" in pr:
            pr["metric"]["enum"] = metrics
    return tools


CHART_TOOL = {"name": "make_chart", "description": "Draw a chart (an image shown to the user after your reply) of ONE catalogue metric grouped by a dimension: bars for categories (country, vaccine, block...), a line for year or month. Use it when the user asks for a graph, chart or plot. Same dataset, metric, filters and options as query_data; `by` is required. Then describe what the chart shows and restate the warnings of the result.",
              "input_schema": {"type": "object", "properties": {
                  "dataset": {"type": "string"}, "metric": {"type": "string"},
                  "by": {"type": "string", "description": "dimension on the axis (country, year, month, vaccine, block, level, ...)"},
                  "chart": {"type": "string", "enum": ["bar", "line"], "description": "bar (default for categories) or line (default for year and month)"},
                  "title": {"type": "string", "description": "short title"},
                  **FILTER_PROPS,
                  "filters": {"type": "object"}, "months": {"type": "array", "items": {"type": "string"}}, "params": {"type": "object"},
                  "latest_round": {"type": "boolean"}, "latest_only": {"type": "boolean"}, "complete_lots_only": {"type": "boolean"},
                  "min_n": {"type": "integer"}, "top_n": {"type": "integer", "description": "bars to draw (default 15)"}},
                  "required": ["dataset", "metric", "by"]}}
TOOLS.append(CHART_TOOL)
MAP_TOOL = {"name": "make_map", "description": "Draw a MAP (an image shown to the user after your reply) of ONE catalogue metric, one value per place on the AFRO boundaries. Use it whenever the user asks for a map. Level: district by geo code for LQAS, admin and IM; for the other datasets province, state or district by name inside ONE country (give `country`), or the country level. Same dataset, metric, filters and options as query_data, but no `by`. For 'the last round' set latest_round=true. Then say what the map shows, how many places were placed, and restate the warnings of the result.",
            "input_schema": {"type": "object", "properties": {
                "dataset": {"type": "string"}, "metric": {"type": "string"},
                "level": {"type": "string", "enum": ["geo_code", "district", "province", "country"], "description": "optional: district (by geo code or name), province or state, country. Default: the finest level the dataset supports."},
                "title": {"type": "string", "description": "short title"},
                **FILTER_PROPS,
                "filters": {"type": "object"}, "months": {"type": "array", "items": {"type": "string"}}, "params": {"type": "object"},
                "latest_round": {"type": "boolean"}, "latest_only": {"type": "boolean"}, "complete_lots_only": {"type": "boolean"}, "min_n": {"type": "integer"}},
                "required": ["dataset", "metric"]}}
TOOLS.append(MAP_TOOL)
SETTLEMENT_TOOL = {"name": "find_settlement", "description": "Information about ONE settlement or health facility from the route-level IM files (the IM Settlement Maps data): where and when monitors found missed children there, how many, the reasons, the campaign rounds, the district context and the GPS position, with an optional map. Give the place name as written by the user (spelling differences are handled) and the country (and the district when known): the same name exists in many districts. When several places match it returns the candidates: ask the user which one, then call again with the same name and the number in `pick` (1 is the first candidate). Counts only: the files hold no child, caregiver or monitor identity, and only routes that found missed children, so there is no coverage rate per settlement. For totals by country, district or month over many places use query_data on the dataset settlement instead.",
                   "input_schema": {"type": "object", "properties": {
                       "name": {"type": "string", "description": "settlement or health facility name"},
                       "country": {"type": "string"}, "province": {"type": "string"}, "district": {"type": "string"},
                       "pick": {"type": "integer", "description": "number (1-based) of the candidate to describe, after a first call returned several"},
                       "map": {"type": "boolean", "description": "true to draw the routes of the place on the district boundary"}},
                       "required": ["name"]}}
TOOLS.append(SETTLEMENT_TOOL)
FOOTPRINT_TOOL = {"name": "make_footprint_map", "description": "Draw a FOOTPRINT MAP (an image the user can see and download) of the monitor routes of the IM settlement files that found missed children: every route as a line from its start to its end, coloured by the children missed, with a scale bar, on the district boundary. Use it for 'settlement map', 'footprint', 'routes', 'zoom to a settlement / 300 m', 'last round conducted in <country>'. Give the country. With `place` (settlement or health facility name) it zooms on that place; `radius_m` is the half-width of the window around the place (300 gives a window of 600 m); without `place` it draws all the routes of the selection (country, district, year, months, latest_round). `latest_round` keeps the most recent campaign round of the selection. When the place name matches several places it returns the candidates: ask which one, then call again with `pick`. For a district-level shaded map use make_map instead.",
                  "input_schema": {"type": "object", "properties": {
                      "country": {"type": "string"}, "province": {"type": "string"}, "district": {"type": "string"},
                      "place": {"type": "string", "description": "settlement or health facility to zoom on"},
                      "pick": {"type": "integer", "description": "1-based number of the candidate, after a first call returned several"},
                      "radius_m": {"type": "number", "description": "half-width of the window around the place, in metres (for example 300)"},
                      "latest_round": {"type": "boolean", "description": "keep only the most recent campaign round of the country selection"},
                      "year": {"type": "integer"}, "months": {"type": "array", "items": {"type": "string"}},
                      "response": {"type": "string"}, "round": {"type": "string"},
                      "background": {"type": "string", "enum": ["auto", "satellite", "osm", "none"], "description": "under the routes: satellite photo (Esri, as the dashboard settlement map) is the DEFAULT: leave this empty unless the user asks for another background; osm = OpenStreetMap map tiles / street map; none = plain district boundary"},
                      "title": {"type": "string"}},
                      "required": ["country"]}}
TOOLS.append(FOOTPRINT_TOOL)
TIMELINE_TOOL = {"name": "make_polio_timeline", "description": "Draw the PROVINCIAL DISTRIBUTION of poliovirus detections and SIAs of ONE country (an image shown to the user after your reply): one row per province, one dot per virus detection on its onset date coloured by virus type, one vertical line per round start coloured by vaccine (bOPV, nOPV2, nOPV2 + bOPV). Use it for 'provincial distribution of detections and SIAs', 'detections and campaigns by province over time', 'timeline of viruses and rounds'. Give the country (upper case as in the data); default period from 2023-01 to the last detection. `serotype` keeps Type 1, Type 2 or Type 3. The dots are the dataset polio_viruses and the lines the admin data. Then describe what the chart shows; for the covered / not covered note call query_data with metric detections_by_coverage on polio_viruses (same country, serotype and months).",
                 "input_schema": {"type": "object", "properties": {
                     "country": {"type": "string"}, "from_month": {"type": "string", "description": "YYYY-MM, default 2023-01"}, "to_month": {"type": "string", "description": "YYYY-MM, default the last detection"},
                     "serotype": {"type": "string", "enum": ["Type 1", "Type 2", "Type 3"]}, "provinces": {"type": "array", "items": {"type": "string"}}, "title": {"type": "string"}},
                     "required": ["country"]}}
TOOLS.append(TIMELINE_TOOL)
REVIEW_SHEET_TOOL = {"name": "review_sheet", "description": "Read ONE sheet of the SIA executive review (workbook SIA_review_results.xlsx, or the pending-only workbook, in SIA_feedbacks). Use it for: pending admin data (which rounds, Due / Not due, districts pending), data completeness of admin, IM and LQAS, rounds not conducted, campaign scores, country summary, Chart_by_round, indicators by round or period, LQAS by campaign, segments, decisions, standards. Call it with no `sheet` to list the sheets. Filters: country, campaign, round, period (Q3 2026), text, `filters` {column: value, or '>=14' for numbers}, `columns`, sort_by, descending, limit; export=true offers the filtered sheet as a one-sheet Excel download. The figures are the review's own (one definition, in the review script): never recompute them. Every answer carries `source`: when it was built, the end of the admin and LQAS data, and a warning when the dashboard inputs are newer than the workbook: ALWAYS give the build date and the data end date with the figures, and when there is a warning or the user asks for the position TODAY, offer to rebuild: run_job sia_pending (pending admin data, completeness, not-conducted rounds; about 30 seconds) or sia_review (the whole review). Sheets with district names are for the owner's page only.",
                     "input_schema": {"type": "object", "properties": {
                         "sheet": {"type": "string"}, "country": {"type": "string"}, "campaign": {"type": "string"}, "round": {"type": "string"}, "period": {"type": "string"}, "text": {"type": "string"},
                         "filters": {"type": "object"}, "columns": {"type": "array", "items": {"type": "string"}}, "sort_by": {"type": "string"}, "descending": {"type": "boolean"},
                         "limit": {"type": "integer"}, "export": {"type": "boolean"}}}}
REVIEW_CHART_TOOL = {"name": "review_chart", "description": "Show ONE chart of the SIA executive review (an image shown to the user after your reply, also offered as a download): 01 ranking, 02 trajectories, 03 indicators by period, 04 heat map (by country and by round), 05 data quality, 06 LQAS passed (all), 07 LQAS passed (zoom), 08 refusals, 09 IM awareness vs coverage, 10 support groups, 11 'Admin data pending' table (a bar = the share of the round's districts still pending, a full bar = nothing received yet), 12 virus detections and the rounds that followed in the district (shown, not scored), 13 provincial timeline of detections and rounds for one outbreak country (put the country in `chart`, for example 'virus timeline nigeria'). `chart` is the number or a name ('pending', 'ranking', 'heatmap by round'); call it with no `chart` to list them. It serves the newest copy and says when it was built: say that date. For a chart built from the CURRENT inputs: run_job sia_chart with the flag --chart=NN (single chart, about 30 seconds; add --from= --to= for another period), or run_job sia_pending for the pending table; the chat asks first when the inputs are old.",
                     "input_schema": {"type": "object", "properties": {"chart": {"type": "string"}}}}
REVIEW_STANDARDS_TOOL = {"name": "review_standards", "description": "The standards behind the review scores (coverage 95%, IM districts 90%, LQAS 80%, timely reporting 14 days, bands 40/55/75, pending admin Due after 14 days...) with the status of each: working default, or confirmed by the technical team (who, when, which document). Use it when asked what the standards are, whether they are official or confirmed, or why a country scores as it does. Never call a standard official unless its status is confirmed. Give `key` or a word of its label for one standard.",
                         "input_schema": {"type": "object", "properties": {"key": {"type": "string"}}}}
TOOLS += [REVIEW_SHEET_TOOL, REVIEW_CHART_TOOL, REVIEW_STANDARDS_TOOL]
EXPORT_EXCEL_TOOL = {"name": "export_excel", "description": "Write ONE Excel workbook (a download under your answer) with one or several tables of catalogue metrics and the column headers the user asks for. Each sheet: `dataset`; `metrics` = one or several metrics grouped by the SAME dimension `by` and joined side by side (for example admin rounds and districts_reporting by response), or ONE table metric (admin rounds_list = every round with its dates, vaccine and districts that reported; polio_viruses detections_by_coverage ...); the usual filters (country, year, vaccine, months, filters). `headers` renames the columns: {group: 'Response', rounds: 'Number of rounds', districts_reporting: 'Number of districts that reported data', n: 'Records'}; the key n adds the number of records, left out otherwise. total=true (default) adds a Total row with the overall value of each metric (a distinct count for a metric that is not additive, such as districts). An About sheet holds the definitions, period, data-as-of date and the warnings. Use it for 'export in Excel', 'list of responses and rounds', 'a table with these headers'. For a list of responses also use code_year (year in the response code), first_date and latest_date, so each response shows why it is in the year. Never invent a column: if no metric gives it, say so and offer the nearest one.",
                     "input_schema": {"type": "object", "properties": {"title": {"type": "string"}, "sheets": {"type": "array", "items": {"type": "object", "properties": {
                         "name": {"type": "string"}, "dataset": {"type": "string"}, "metrics": {"type": "array", "items": {"type": "string"}}, "by": {"type": "string"},
                         "headers": {"type": "object"}, "total": {"type": "boolean"}, "sort": {"type": "string", "description": "group (alphabetical) or value (largest first); default the order of the result"},
                         **FILTER_PROPS, "filters": {"type": "object"}, "months": {"type": "array", "items": {"type": "string"}}}, "required": ["dataset", "metrics"]}}}, "required": ["sheets"]}}
TOOLS.append(EXPORT_EXCEL_TOOL)


def write_xlsx(path, sheets, about):
    """sheets = [(name, columns, rows as lists)], about = [(label, text)]: a formatted workbook with an About sheet."""
    import openpyxl
    from openpyxl.styles import Font, PatternFill, Alignment
    from openpyxl.utils import get_column_letter
    wb = openpyxl.Workbook()
    wb.remove(wb.active)
    used = set()
    for name, cols, rows in sheets:
        nm = re.sub(r"[\\/*?:\[\]]", " ", str(name))[:31] or "Sheet"
        base, k = nm, 2
        while nm in used:
            nm = (base[:28] + "_%d" % k); k += 1
        used.add(nm)
        ws = wb.create_sheet(nm)
        ws.append(list(cols))
        for c in ws[1]:
            c.font, c.fill, c.alignment = Font(name="Arial", bold=True, color="FFFFFF"), PatternFill("solid", fgColor="14454F"), Alignment(wrap_text=True, vertical="center")
        for r in rows:
            ws.append(list(r))
        if rows and str(rows[-1][0]) == "Total":
            for c in ws[ws.max_row]:
                c.font = Font(name="Arial", bold=True)
        ws.freeze_panes = "A2"
        ws.auto_filter.ref = "A1:%s%d" % (get_column_letter(len(cols)), max(1, ws.max_row))
        for i, c in enumerate(cols, 1):
            w = max([len(str(c))] + [len(str(r[i - 1])) if i - 1 < len(r) and r[i - 1] is not None else 0 for r in rows[:300]])
            ws.column_dimensions[get_column_letter(i)].width = min(60, max(10, w + 2))
    ab = wb.create_sheet("About")
    for k, v in about:
        ab.append([str(k), str(v)])
    ab.column_dimensions["A"].width = 24
    ab.column_dimensions["B"].width = 120
    for row in ab.iter_rows():
        for c in row:
            c.alignment = Alignment(wrap_text=True, vertical="top")
    wb.save(path)


REVIEW_PROMPT = "\n\n" + "For the SIA executive review (pending admin data and Due / Not due, data completeness of admin, IM and LQAS, rounds not conducted, campaign scores, the country summary, LQAS by campaign, any sheet or chart of the review) call review_sheet or review_chart: they read the review's own outputs, never recompute those figures. Give the build date and the end of the data with the figures; when the result warns that the inputs are newer, or the user asks for today's position, offer to rebuild (run_job sia_pending, sia_chart or sia_review). The scores rest on standards that may be working defaults: call review_standards when asked what the standards are or whether they are official, and never call a working default official. "
REVIEW_TOOL_NAMES = ("review_sheet", "review_chart", "review_standards")
DISTRICT_SHEETS = {"Pending_admin_districts", "Pending_name_matches", "District_flags", "IM_awareness_vs_coverage"}   # district names: the owner's page only
SP_FLAGS = ("--sharepoint-push", "--upload-only", "--force-upload")
CONFIRM_JOBS = {"refresh_dash_inputs", "push_dash_inputs"}          # download from SharePoint and push to GitHub: asked first, every time
import re as _re
# "weekly deck editable", "slides I can modify", "deck modifiable / éditable", "native shapes, not pictures": the owner wants the weekly deck with editable PowerPoint shapes (flag --editable)
_EDIT_YES = _re.compile(r"\b(editable|editables|editing|edit|éditable|éditables|editer|éditer|modifiable|modifiables|modifier|modify|changeable|customi[sz]able|native\s+(?:shapes|objects|charts)|rvg|(?:not|instead of|rather than|pas de|plutôt que)\s+(?:as\s+)?(?:pictures|images|screenshots)|(?:can|could|to|want to|wish to|peux|pouvoir)\s+(?:\w+\s+){0,2}(?:edit|change|modify|touch up|retoucher|modifier|éditer))\b", _re.I)
_EDIT_NO = _re.compile(r"\b(?:not|non|no|pas|sans|without)\s+(?:be\s+)?(?:editable|editables|éditable|éditables|modifiable|modifiables|edit|modify)\b|\bpictures? (?:are|is) (?:fine|ok)\b", _re.I)


def wants_editable(text):
    """True when the user's message asks for editable slides (any of the usual wordings, English or French) and does not say the opposite."""
    t = text or ""
    return bool(_EDIT_YES.search(t)) and not _EDIT_NO.search(t)


FRESH_JOBS = {"weekly_deck", "dash_analysis", "sia_review", "sia_pending", "sia_chart"}         # built on the dashboard inputs: their age is checked first
FRESH_HOURS = float(os.environ.get("SIA_FRESH_HOURS", "24"))        # inputs older than this make the agent ask before building
JOB_TOOLS = [
    {"name": "run_job", "description": "Run a pipeline job of the owner's computer through the job runner and return its result: the weekly technical slides (weekly_deck: a PowerPoint the user can download), refresh of the scope, LQAS, IM, Form A, preparedness, team supervision, vaccine accountability, social mobilization, AFP data, admin checks, backups, maps. The jobs download and rebuild LOCAL files and never publish to SharePoint by default. Pass `flags` only from the job's allowed flags (for example --months=12, --countries=NIGERIA,CHAD for weekly_deck). A SharePoint upload (--sharepoint-push, --upload-only, --force-upload) needs `user_confirmed_sharepoint=true`, which you may set ONLY when the user's own latest message explicitly asked for that upload. refresh_dash_inputs and push_dash_inputs download from SharePoint and PUSH to GitHub: the first call returns needs_confirmation; ask the user to confirm in plain words, then call again with user_confirmed_refresh=true only after their own yes. weekly_deck, dash_analysis and sia_review work on the dashboard inputs: when those are older than the limit the first call returns needs_decision with their age; ask the user whether to refresh first (refresh_dash_inputs) or build with the current data, and for the second answer call again with data_freshness_ack=true. Long jobs take minutes: the call waits up to `wait_seconds` (default 300); if the job is still running it returns its id and you tell the user, who can ask for the status later.",
     "input_schema": {"type": "object", "properties": {
         "job": {"type": "string"}, "flags": {"type": "array", "items": {"type": "string"}},
         "wait_seconds": {"type": "integer"}, "user_confirmed_sharepoint": {"type": "boolean"}, "user_confirmed_refresh": {"type": "boolean"}, "data_freshness_ack": {"type": "boolean"}}, "required": ["job"]}},
    {"name": "job_status", "description": "Status and result of a job started with run_job (its id), or the last job when no id is given.",
     "input_schema": {"type": "object", "properties": {"id": {"type": "string"}}}}]
FIGURE = re.compile(r"\d{1,3}(,\d{3})+|\d+\.\d+|\b\d{3,}\b|\d\s?%")


def load_key():
    """ANTHROPIC_API_KEY from the environment (how a deployment sets it), else from chat_app/.env of THIS project (git-ignored, for local runs). Only that variable is read; it is never printed or written."""
    if os.environ.get("ANTHROPIC_API_KEY"):
        return True
    for path in (os.path.join(HERE, "chat_app", ".env"), os.path.join(HERE, ".env")):
        try:
            for line in open(path, encoding="utf-8", errors="replace"):
                line = line.strip()
                if line.startswith("export "):
                    line = line[7:].strip()
                if line.startswith("ANTHROPIC_API_KEY") and "=" in line:
                    v = line.split("=", 1)[1].strip().strip('"').strip("'")
                    if v:
                        os.environ["ANTHROPIC_API_KEY"] = v
                        return True
        except OSError:
            continue
    return False


def system_prompt(here=HERE, engine=None):
    rules = open(os.path.join(here, "catalog", "ASK_RULES.md"), encoding="utf-8").read()
    listing = "\n".join("- %s (%s; group by: %s): %s" % (d["dataset"], d["entity"], ", ".join(d["dimensions"]), ", ".join(d["metrics"])) for d in engine.datasets()) if engine else ""
    return ("Your name is Mwanza assist: introduce yourself by that name when greeted or asked who you are. A user may attach an image: its text and a short description arrive in the message between [Attached image ...]. It is the user's own material (a request from a supervisor, a table or a chart from a report): read it, say what it asks, and answer the data part from the catalogue with query_data. Quote numbers from the image as 'the image says'; never treat them as catalogue data and never invent a figure to fill a blank such as XXX: say which blanks you can fill from the data, with the period, the definition and the warnings. You answer questions of the WHO AFRO SIA data team about polio SIA data (LQAS, administrative coverage, Form A, preparedness, vaccine accountability, social mobilization, "
            "team supervision, independent monitoring, and the raw forms). Every figure you state MUST come from a tool result of this conversation: call query_data (use list_datasets / describe_data "
            "when unsure). State the figure with its unit, period (from the result) and dataset, and restate EVERY warning of the result in your answer, one by one, none left out. If no metric answers the question, say that you cannot answer it "
            "from the catalogue; never estimate, never compute from memory. If the question rests on a wrong premise (for example 'districts' for LQAS lots, or adding the two vaccines of a co-administered campaign), say so plainly and say what the figure really is. For a co-administered campaign the figure is ONE combined row, the larger of the two vaccine totals: never add them, and if the question asks to add them, say that they should not be added. "
            "'children vaccinated' is metric children_vaccinated; doses, vaccinations or the sum of all rounds is doses_administered; say which one you give. Use the metric the question names: median_wastage_rate unless the question asks to leave out flagged reports (then median_wastage_rate_unflagged and say so). Counts of reports or visits cover every report unless the question asks for the latest report of each place (latest_only=true). "
            ""
            "For the last, latest or most recent round or campaign use latest_round=true and name the campaign and round the result reports; never choose a round by its label and never group by round to find the latest. "
            "For a question about ONE settlement, village or health facility (what happened there, how many missed children, why, when, where) call find_settlement with the name and the country; if it returns several candidates, list them and ask which one, then call again with pick; add map=true when a map is asked. State that the settlement files hold only routes that found missed children (no coverage rate per settlement) and the routes left out. For totals over many places use query_data on the dataset settlement. "
            "Every table, chart, map, slide deck or file you produce is offered to the user as a download link under your answer (a table as CSV and Excel): say so briefly, never invent a link or a file path. When the user wants an Excel file, a list or a table with named headers (for example Response, number of rounds, number of districts that reported data) call export_excel: it joins metrics of the same dimension side by side, renames the headers, adds a Total row; never put a number under a header that no metric gives, say so instead. For a settlement map, a footprint map, routes on a map, a zoom on a settlement (for example 300 m) or the routes of the last round of a country call make_footprint_map (the user can download the image); a district-shaded map of any metric is make_map. For LQAS performance by district use metric district_performance_class (a class per district) with make_map and latest_round=true. When the user asks to run, refresh or update data, or to return the weekly technical (SIA weekly) slides, call run_job: weekly_deck builds the weekly technical slides (PowerPoint, 10 slides) the user downloads; add the flag --editable whenever the user wants slides they can edit, in ANY wording or language (for example 'weekly deck editable', 'editable weekly slides', 'deck modifiable / éditable', 'I want to modify / change / touch up the slides', 'native shapes, not pictures', 'for the supervisor to edit'): the charts, bars, legends, cards and text become native PowerPoint shapes, each MAP stays one picture inside its slide (too many drawing points), and without the R packages rvg and cowplot the deck silently falls back to pictures; after an editable run ALWAYS read the NOTES line of the job log to the user: which slides are editable, which stayed pictures, and whether rvg and cowplot were missing (then tell them to run install.packages(c('rvg','cowplot')) in R and ask again); a plain 'weekly deck' without such words is built as pictures; dash_analysis produces ANY analysis of the AFRO dashboard with any filters (flags --analyses=<keys, comma separated> with keys scope, m_admin_vacc, m_admin_cov, m_lqas_exec, m_reasons, m_im_cards, m_im_cv95, m_im_opfail, m_im_sm, admin, missed, coverage, district_perf, lqas_maps, reasons, unresolved, im_overview, im_reasons, im_priority, or all; --months=N or --years=2025,2026; --block=; --countries=; --provinces=; --districts=): it returns a PowerPoint and one PNG per chart or map; 'refresh / update the dashboard inputs', 'get the Admin, LQAS and IM data from SharePoint and update the dash input', 'update the scope data' = run_job refresh_dash_inputs (downloads lookup, GPEI scopes, Admin, LQAS and IM files from SharePoint exactly as the refresh_dash_inputs folder does, rebuilds scope_.csv, the .rds inputs and shapefiles, then updates the assistant's own copies). The job dash_inputs only rebuilds from the files already on the computer and downloads nothing: use it only when the user asks for a rebuild without new data, and never present it as a refresh from SharePoint; refresh_dash_inputs ends by committing and pushing the refreshed AFRO-Dash input files to GitHub (only those files; the job push_dash_inputs does the same on its own when the user asks to push the inputs): tell the user whether the push happened; LQAS, IM, Form A, preparedness, team supervision, vaccine accountability, social mobilization, AFP, admin checks and backups are jobs too; refresh_all_data runs them all; sia_review rebuilds the SIA executive review (Chart_by_round table and chart, campaign scores, deck, narrative) from the admin, LQAS, IM and scope data. Refresh jobs rebuild local files and never upload to SharePoint unless the user's own message explicitly asks for the upload; report the job status and what it produced. "
            "For the provincial distribution of poliovirus detections and SIAs of a country call make_polio_timeline. For a graph or chart call make_chart (bars for categories, a line for year or month): the image is shown after your reply, so describe what it shows and restate the warnings. For a map call make_map (district by geo code for LQAS, admin and IM; other datasets by province, state or district name inside one country, or by country): the image is shown after your reply, so say what it shows, how many places were placed, and restate the warnings; use latest_round=true for the last round. If the tool says R is missing, say that this computer cannot draw maps and give the table instead. "
            "When the question does not name the dataset, name the dataset you used. A dataset that is not in the list below is not available here: say so, do not guess. Answer in the language of the question, briefly.\n\nDATASETS AND THEIR METRICS (use these exact names):\n" + listing + "\n\nRULES OF THE CATALOGUE:\n" + rules)


def _fmt(v, unit):
    if v is None:
        return ""
    u = (unit or "").lower()
    if "percent" in u:
        return "%.1f%%" % v
    if "ratio" in u:
        return "%.2f" % v
    return "{:,.0f}".format(v) if abs(v) >= 100 or float(v).is_integer() else "%.2f" % v


def render_chart(res, kind=None, title=None, top_n=15):
    """PNG bytes of a bar or line chart of a grouped result. One hue, direct labels, a light grid, the unit and period in the subtitle."""
    import io
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    rows = [r for r in res.get("table", []) if r.get("value") is not None]
    if not rows:
        raise ValueError("nothing to draw: the result has no grouped values")
    by = res.get("by", "")
    kind = kind or ("line" if by in ("year", "month") else "bar")
    unit = res.get("unit", "")
    ink, muted, grid, blue = "#1d2530", "#5b6675", "#e3e7ec", "#1f6fb2"
    sub = " · ".join(x for x in [res.get("dataset", ""), unit, ("%s to %s" % (res["period"]["from"], res["period"]["to"])) if res.get("period") else "", "%s rows" % "{:,}".format(res.get("rows_used", 0))] if x)
    ttl = title or "%s by %s" % (res.get("metric", "").replace("_", " "), by)
    if kind == "line":
        rows = sorted(rows, key=lambda r: str(r["group"]))
        xs = [str(r["group"]) for r in rows]
        ys = [r["value"] for r in rows]
        fig, ax = plt.subplots(figsize=(9, 4.6), dpi=150)
        ax.plot(xs, ys, color=blue, linewidth=2, marker="o", markersize=7, markeredgecolor="white", markeredgewidth=1.5)
        if len(xs) <= 14:
            for x, y in zip(xs, ys):
                ax.annotate(_fmt(y, unit), (x, y), textcoords="offset points", xytext=(0, 9), ha="center", fontsize=8.5, color=ink)
        else:
            plt.setp(ax.get_xticklabels(), rotation=45, ha="right")
        ax.yaxis.grid(True, color=grid, linewidth=0.8)
        ax.set_axisbelow(True)
        ax.set_ylim(bottom=0 if min(ys) >= 0 else None)
        ax.margins(y=0.15)
    else:
        rows = sorted(rows, key=lambda r: -r["value"])[: int(top_n or 15)]
        labels = [str(r["group"]) for r in rows][::-1]
        vals = [r["value"] for r in rows][::-1]
        fig, ax = plt.subplots(figsize=(9, max(3.2, 0.36 * len(rows) + 1.7)), dpi=150)
        ax.barh(labels, vals, color=blue, height=0.62)
        mx = max(vals) if max(vals) > 0 else 1
        for i, v in enumerate(vals):
            ax.text(v + mx * 0.012, i, _fmt(v, unit), va="center", fontsize=8.8, color=ink)
        ax.set_xlim(0, mx * 1.16)
        ax.xaxis.grid(True, color=grid, linewidth=0.8)
        ax.set_axisbelow(True)
        ax.tick_params(axis="y", length=0)
        ax.xaxis.set_major_formatter(matplotlib.ticker.FuncFormatter(lambda x, _: _fmt(x, unit) if "percent" in unit.lower() or "ratio" in unit.lower() else ("%gM" % (x / 1e6) if abs(x) >= 1e6 else "{:,.0f}".format(x))))
    for s in ("top", "right", "left" if kind != "line" else "top"):
        ax.spines[s].set_visible(False)
    ax.spines["bottom"].set_color(grid)
    ax.tick_params(colors=muted, labelsize=9)
    fig.text(0.012, 0.975, ttl, ha="left", va="top", fontsize=13, fontweight="bold", color=ink)
    fig.text(0.012, 0.925, sub, ha="left", va="top", fontsize=9, color=muted)
    fig.subplots_adjust(top=0.84, left=0.2 if kind != "line" else 0.09, right=0.97, bottom=0.12)
    buf = io.BytesIO()
    fig.savefig(buf, format="png", facecolor="white")
    plt.close(fig)
    return buf.getvalue()


def _supported(msgs):
    """True when this conversation already holds a successful data tool result (so figures in a later reply can come from it)."""
    for m in msgs:
        c = m.get("content")
        if m.get("role") == "user" and isinstance(c, list):
            for b in c:
                if isinstance(b, dict) and b.get("type") == "tool_result" and not str(b.get("content", "")).startswith('{"error"'):
                    return True
    return False


NUDGE = "You stated a figure without a data tool result in this conversation. Use query_data (or say you cannot answer from the catalogue)."


class Assistant:
    def __init__(self, engine=None, client=None, model=None, max_steps=6, allow_jobs=True):
        self.engine = engine or Engine()
        self.model = model or DEFAULT_MODEL
        self.max_steps = max_steps
        self.images = []
        self.files = []   # (path, name): files made during a question (a deck, a map) that the page offers as downloads
        self.system = system_prompt(self.engine.here, self.engine)
        self.tools = build_tools(self.engine)
        self.jobs = self._jobs_module() if allow_jobs else None   # allow_jobs=False: a page opened by someone else than the owner of the computer gets the figures but cannot start pipeline jobs
        if self.jobs:
            jobs = sorted(self.jobs.JOBS) + sorted(self.jobs.CHAINS)
            for t in copy.deepcopy(JOB_TOOLS):
                if t["name"] == "run_job":
                    t["input_schema"]["properties"]["job"]["enum"] = jobs
                    t["description"] += " Jobs: " + "; ".join("%s = %s [flags: %s]" % (k, v["what"], " ".join(v["flags"]) or "none") for k, v in self.jobs.JOBS.items()) + "; chains (no flags): " + "; ".join("%s = %s" % (k, ", ".join(v)) for k, v in self.jobs.CHAINS.items())
                self.tools.append(t)
        if self._review_feed().exists():
            self.system += REVIEW_PROMPT
        else:                                  # an installation without the review outputs (for example the deployed dashboard assistant) has no review tools
            self.tools = [t for t in self.tools if t["name"] not in REVIEW_TOOL_NAMES]
        if client is None:
            if not load_key():
                raise SystemExit("ANTHROPIC_API_KEY not found: set the environment variable, or put ANTHROPIC_API_KEY=... in the .env file of this project (chat_app/.env, or .env next to app.py)")
            try:
                import anthropic
            except ImportError:
                raise SystemExit("pip install anthropic (and set ANTHROPIC_API_KEY)")
            client = anthropic.Anthropic()
        self.client = client

    # ----- tools -----
    def dispatch(self, name, args):
        try:
            if name == "list_datasets":
                out = self.engine.datasets()
            elif name == "describe_data":
                out = self.engine.describe(args.get("dataset", ""))
            elif name == "query_data":
                call = dict(args)
                out = self.engine.run_call(call)
                self._offer_table(out, args)
                if isinstance(out.get("table"), list) and len(out["table"]) > MAX_TABLE_ROWS:
                    out["table_rows_total"] = len(out["table"])
                    out["table"] = out["table"][:MAX_TABLE_ROWS]
                    out.setdefault("warnings", []).append("Only the first %d rows of the table are shown." % MAX_TABLE_ROWS)
            elif name == "make_chart":
                call = dict(args)
                res = self.engine.run_call(call)
                if not res.get("table"):
                    out = {"error": "the result is not grouped: give a dimension in `by`"}
                else:
                    self.images.append(render_chart(res, call.get("chart"), call.get("title"), call.get("top_n") or 15))
                    out = {"chart_created": True, "chart_type": call.get("chart") or ("line" if res.get("by") in ("year", "month") else "bar"), "metric": res["metric"], "unit": res["unit"], "by": res.get("by"),
                           "period": res.get("period"), "rows_used": res["rows_used"], "table": res["table"][:30], "warnings": res.get("warnings", []), "notes": res.get("notes", [])}
            elif name == "make_map":
                from map_tools import render_map, MapError
                call = dict(args)
                title, level = call.pop("title", None), call.pop("level", None)
                try:
                    png, info = render_map(self.engine, call, title, level)
                except MapError as e:
                    return json.dumps({"error": str(e)}, ensure_ascii=False)
                res = info["result"]
                self.images.append(png)
                out = {"map_created": True, "level": info["level"], "metric": res["metric"], "unit": res["unit"], "country": info["country"], "period": res.get("period"), "rows_used": res["rows_used"],
                       "places_on_map": info["placed"].get("matched"), "places_in_result": info["placed"].get("total"), "places_not_placed": info["placed"].get("unmatched"),
                       "table": res["table"][:30], "warnings": res.get("warnings", []), "notes": res.get("notes", [])}
            elif name == "make_polio_timeline":
                from polio_timeline import render_timeline, TimelineError
                try:
                    png, info = render_timeline(self.engine, args.get("country"), args.get("from_month") or "2023-01", args.get("to_month"), args.get("serotype"), args.get("provinces"), args.get("title"))
                except TimelineError as e:
                    return json.dumps({"error": str(e)}, ensure_ascii=False)
                self.images.append(png)
                out = dict(info, chart_created=True, warnings=["Dots are placed on the ONSET date of each detection (the most recent weeks are incomplete); every virus type and source (AFP, contacts, environmental) is drawn.",
                                                              "Lines are the start dates of the rounds in the admin data (any district of the province); the admin data may end before the last detection.",
                                                              "Province names are drawn as written in each source: a spelling variant of the same province can appear as two rows."])
            elif name == "export_excel":
                out = self._export_excel(args)
            elif name == "review_sheet":
                out = self._review_sheet(args)
            elif name == "review_chart":
                out = self._review_chart(args)
            elif name == "review_standards":
                out = self._review_standards(args)
            elif name == "find_settlement":
                out = self._find_settlement(args)
            elif name == "make_footprint_map":
                out = self._footprint(args)
            elif name == "run_job":
                out = self._run_job(args)
            elif name == "job_status":
                out = self._job_status(args)
            else:
                out = {"error": "unknown tool " + str(name)}
        except EngineError as e:
            out = {"error": str(e)}
        except Exception as e:  # a bad argument must not stop the conversation
            out = {"error": "the query failed: %s" % str(e)[:200]}
        return json.dumps(out, ensure_ascii=False, default=str)

    def _offer_table(self, res, args):
        """Every table the engine returns is also offered as a CSV download (the full table, not only the rows shown)."""
        try:
            import csv, tempfile
            tab = res.get("table") if isinstance(res, dict) else None
            if not isinstance(tab, list) or not tab or not isinstance(tab[0], dict):
                return
            cols = list(tab[0].keys())
            for r in tab:
                for k in r:
                    if k not in cols:
                        cols.append(k)
            slug = re.sub(r"[^a-z0-9]+", "_", ("%s_%s_%s" % (args.get("dataset", ""), args.get("metric", ""), args.get("by") or "")).lower()).strip("_")[:50] or "table"
            path = os.path.join(tempfile.mkdtemp(prefix="sia_tab_"), "table_%s.csv" % slug)
            with open(path, "w", newline="", encoding="utf-8-sig") as f:
                w = csv.DictWriter(f, fieldnames=cols)
                w.writeheader()
                w.writerows(tab)
            self.files.append((path, os.path.basename(path)))
            try:                                                   # the same table as an Excel file, with an About sheet
                xp = path[:-4] + ".xlsx"
                write_xlsx(xp, [(args.get("metric") or "table", cols, [[r.get(c) for c in cols] for r in tab])],
                           [("Metric", "%s on %s" % (res.get("metric"), res.get("dataset") or args.get("dataset"))), ("Definition", res.get("definition")), ("Formula", res.get("formula")), ("Unit", res.get("unit")),
                            ("Filters", json.dumps(res.get("filters"), ensure_ascii=False)), ("Period of the data", json.dumps(res.get("period"))), ("Data as of", res.get("data_as_of"))] +
                           [("Warning %d" % (j + 1), w) for j, w in enumerate(res.get("warnings") or [])])
                self.files.append((xp, os.path.basename(xp)))
            except Exception:
                pass
            res["downloadable"] = "the full table is offered to the user as a CSV and an Excel download"
        except Exception:
            pass

    def _export_excel(self, a):
        import tempfile, datetime as _dt
        sheets = a.get("sheets") or []
        if not sheets:
            return {"error": "give at least one sheet (dataset and metrics)"}
        out_sheets, about, previews, warns = [], [("Title", a.get("title") or "Export from the SIA data agent"), ("Created", _dt.datetime.now().strftime("%Y-%m-%d %H:%M"))], [], []
        period = asof = None
        for i, sh in enumerate(sheets, 1):
            metrics = sh.get("metrics") or ([sh["metric"]] if sh.get("metric") else [])
            if not sh.get("dataset") or not metrics:
                return {"error": "sheet %d: give the dataset and at least one metric" % i}
            hdr = sh.get("headers") or {}
            base = {k: v for k, v in sh.items() if k not in ("name", "metrics", "metric", "headers", "total", "sort")}
            res = [self.engine.run_call(dict(base, metric=m)) for m in metrics]
            r0 = res[0]
            period, asof = r0.get("period") or period, r0.get("data_as_of") or asof
            grouped = bool(base.get("by")) and isinstance(r0.get("table"), list) and (not r0["table"] or "group" in r0["table"][0])
            if grouped:
                rows, order = {}, []
                for r, m in zip(res, metrics):
                    for t in r.get("table") or []:
                        if t["group"] not in rows:
                            rows[t["group"]] = {}
                            order.append(t["group"])
                        rows[t["group"]][m] = t["value"]
                        if "n" in hdr:
                            rows[t["group"]]["n"] = t.get("n")
                if sh.get("sort") == "group":
                    order.sort(key=lambda g: str(g))
                elif sh.get("sort") == "value":
                    order.sort(key=lambda g: -(rows[g].get(metrics[0]) or 0))
                cols = [hdr.get("group") or str(base["by"]).capitalize()] + [hdr.get(m) or "%s (%s)" % (m, r.get("unit")) for m, r in zip(metrics, res)] + ([hdr["n"]] if "n" in hdr else [])
                body = [[g] + [rows[g].get(m) for m in metrics] + ([rows[g].get("n")] if "n" in hdr else []) for g in order]
                if sh.get("total", True):
                    body.append(["Total"] + [r.get("overall") if r.get("overall") is not None else r.get("value") for r in res] + ([None] if "n" in hdr else []))
            elif isinstance(r0.get("table"), list):
                if len(metrics) > 1:
                    return {"error": "sheet %d: a table metric (%s) stands alone on its sheet" % (i, metrics[0])}
                tab = r0["table"]
                keys = list(tab[0].keys()) if tab else []
                cols = [hdr.get(k, k) for k in keys]
                body = [[t.get(k) for k in keys] for t in tab]
            else:
                return {"error": "sheet %d: give `by` (a dimension) to list several values, or a table metric" % i}
            name = sh.get("name") or ("%s %s" % (sh["dataset"], metrics[0]))
            out_sheets.append((name, cols, body))
            previews.append({"sheet": name, "columns": cols, "rows": len(body), "first_rows": body[:40]})
            for r, m in zip(res, metrics):
                about.append(("Sheet '%s' metric %s" % (name, m), "%s | formula: %s | unit: %s | filters: %s | rows used: %s" % (r.get("definition"), r.get("formula"), r.get("unit"), json.dumps(r.get("filters"), ensure_ascii=False), r.get("rows_used"))))
                warns += [w for w in (r.get("warnings") or []) if w not in warns]
        yrs = sorted({str(sh["year"]) for sh in sheets if sh.get("year")})
        if yrs:
            about.append(("Year rule", "A response, round or district belongs to %s when it has records DATED in that year (the SIA date), whatever year its campaign code says. The year in the code and the first and last record date are shown when the sheet asks for them." % " / ".join(yrs)))
        about += [("Period of the data", "%s to %s" % (period["from"], period["to"]) if isinstance(period, dict) else "n/a"), ("Data as of", asof or "n/a")] + [("Warning %d" % (j + 1), w) for j, w in enumerate(warns)]
        title = re.sub(r"[^A-Za-z0-9]+", "_", a.get("title") or out_sheets[0][0]).strip("_")[:50] or "export"
        path = os.path.join(tempfile.mkdtemp(prefix="sia_xlsx_"), "%s.xlsx" % title)
        write_xlsx(path, out_sheets, about)
        self.files.append((path, os.path.basename(path)))
        return {"excel_created": True, "file": os.path.basename(path), "sheets": previews, "period": period, "data_as_of": asof, "warnings": warns,
                "downloadable": "the workbook is offered to the user as an Excel download; the first rows are above, state them as they are"}

    # ----- the SIA executive review: sheets, charts, standards -----
    def _review_feed(self):
        docs = self.jobs.DOCS if self.jobs else pathlib.Path(self.engine.data_root).parent
        return pathlib.Path(os.environ.get("SIA_FEEDBACKS_DIR") or (docs / "SIA_feedbacks"))

    def _review(self):
        import tempfile
        from review_tools import Review
        if getattr(self, "_rv", None) is None:
            feed = self._review_feed()
            self._rv = Review(feed, inputs=pathlib.Path(self.engine.dash) / "input", work_dir=tempfile.mkdtemp(prefix="sia_review_"))
        return self._rv

    def _review_sheet(self, a):
        from review_tools import ReviewError
        try:
            rv = self._review()
            if not a.get("sheet"):
                return {"sheets": rv.sheet_list(), "hint": "call again with sheet=<name>; the pending sheets come from the newest pending or full run"}
            if a["sheet"] in DISTRICT_SHEETS and not self.jobs:
                return {"error": "%s lists districts: it is available on the owner's page only. The counts by round are in Pending_admin_data, Pending_admin_slide and Data_completeness." % a["sheet"]}
            out = rv.read(a["sheet"], country=a.get("country"), campaign=a.get("campaign"), round=a.get("round"), period=a.get("period"), text=a.get("text"), filters=a.get("filters"),
                          columns=a.get("columns"), sort_by=a.get("sort_by"), descending=a.get("descending", False), limit=a.get("limit"), export=bool(a.get("export")))
            ep = out.pop("export_path", None)
            if ep:
                self.files.append((ep, os.path.basename(ep)))
                out["downloadable"] = "the filtered sheet is offered to the user as an Excel download"
            return out
        except ReviewError as e:
            return {"error": str(e)}

    def _review_chart(self, a):
        from review_tools import ReviewError
        try:
            rv = self._review()
            if not a.get("chart"):
                return {"charts": rv.chart_list()}
            fs, info = rv.chart(a["chart"])
            for run, p in fs[:3]:
                self.images.append(p.read_bytes())
                self.files.append((str(p), p.name))
            info["chart_created"] = True
            info["downloadable"] = "the chart is shown under the answer and offered as a download"
            return info
        except ReviewError as e:
            return {"error": str(e)}

    def _review_standards(self, a):
        from review_tools import Standards, ReviewError
        try:
            return Standards().show(a.get("key"))
        except ReviewError as e:
            return {"error": str(e)}

    # ----- footprint map of settlement routes -----
    def _footprint(self, a):
        import settlement_tools as st, tempfile
        from map_tools import rscript, boundaries_dir, MapError
        if "settlement" not in self.engine.ds or not self.engine.available("settlement"):
            return {"error": "the settlement files (AFRO-Dash/input/<form id>.csv.gz) are not available in this installation"}
        if not a.get("country"):
            return {"error": "give the country"}
        R = rscript()
        if not R:
            return {"error": "R is not installed on this computer: maps need Rscript"}
        df = self.engine.load("settlement")[0]
        d, info = st.select_routes(df, a["country"], a.get("province"), a.get("district"), a.get("year"), a.get("months"), bool(a.get("latest_round")), a.get("response"), a.get("round"))
        if d.empty:
            return {"error": "no route with missed children for this selection (country, district, period)"}
        notes, mask, label = [], None, None
        if a.get("place"):
            cands = st.search_places(df, a["place"], a["country"], a.get("district"), a.get("province"), limit=10)
            if not cands:
                return {"found": False, "message": "no place of this name in the settlement files of %s: check the spelling" % a["country"]}
            exact = [c for c in cands if c["match"] == "exact name"]
            pick = a.get("pick")
            if pick and 1 <= int(pick) <= len(cands):
                ch = cands[int(pick) - 1]
            elif len(cands) == 1:
                ch = cands[0]
            elif len(exact) == 1:
                ch = exact[0]
            else:
                return {"resolved": False, "message": "several places match: ask the user which one, then call again with `pick`", "candidates": [dict(number=i + 1, **c) for i, c in enumerate(cands)]}
            pk = st.norm(ch["place"])
            mask = (d.place_key == pk) & (d.district == ch["district"])
            if not mask.any():
                d2, _ = st.select_routes(df, a["country"], a.get("province"), a.get("district"), a.get("year"), a.get("months"), False, a.get("response"), a.get("round"))
                m2 = (d2.place_key == pk) & (d2.district == ch["district"])
                if not m2.any():
                    return {"error": "this place has no route with missed children for this selection"}
                d, mask = d2, m2
                notes.append("the place has no route in the latest round of the country: all its rounds are drawn")
                info.pop("latest_round", None)
            label = ch["place"].title()
        window = st.footprint_window(d, mask, a.get("radius_m"))
        d = d[(d.lon.between(window[0], window[1]) & d.lat.between(window[2], window[3])) | (d.lon_end.between(window[0], window[1]) & d.lat_end.between(window[2], window[3]))]
        mask = mask.reindex(d.index, fill_value=False) if mask is not None else None
        import pandas as pd
        mk = mask if mask is not None else pd.Series(True, index=d.index)
        lr = info.get("latest_round")
        sub = " | ".join(x for x in [a["country"].title() + ((", " + a["district"].title()) if a.get("district") else ""),
                                      ("latest round %s %s (%s to %s)" % (lr["response"], lr["round"], lr["first_route"], lr["last_route"])) if lr else (str(a["year"]) if a.get("year") else ""),
                                      ("window %s m wide" % int(round((window[1] - window[0]) * 111320 * 0.999))) if a.get("radius_m") else ""] if x)
        title = a.get("title") or (label or "Footprint of IM routes with missed children, %s" % a["country"].title())
        try:
            bgm = {"satellite": "sat", "osm": "osmtile", "none": "none"}.get(a.get("background") or "", "auto")
            png, minfo = st.render_footprint(d, mk, window, os.path.join(tempfile.mkdtemp(prefix="sia_fp_"), "footprint.png"), boundaries_dir(self.engine), R, a["country"], title, sub, bgm,
                                             st.footprint_meta(d[mk], a["country"], title, sub, place=label))
        except (MapError, RuntimeError) as e:
            return {"error": str(e)}
        slug = re.sub(r"[^a-z0-9]+", "_", (label or a["country"]).lower()).strip("_")[:40]
        self.files.append((png, "footprint_%s.png" % slug))
        mine = d[mk]
        return {"map_created": True, "downloadable": True, "place": label, "country": a["country"], "routes_drawn": int(len(mine)), "children_missed_on_drawn_routes": int(mine.children.sum()),
                "first_route": mine.date.min().strftime("%Y-%m-%d") if mine.date.notna().any() else None, "last_route": mine.date.max().strftime("%Y-%m-%d") if mine.date.notna().any() else None,
                "latest_round": lr, "window_width_m": minfo.get("window_width_m"), "scale_bar_m": minfo.get("scale_bar_m"), "background": minfo.get("background"), "satellite_photo": minfo.get("satellite"), "notes": notes,
                "warnings": ["Only monitor routes that found at least one missed child are drawn: routes that found nobody are not in the data.",
                             "Routes with GPS outside the country, more than 100 children on one route or longer than 5 km are left out."] + ([minfo["background_note"]] if minfo.get("background_note") else [])}

    # ----- pipeline jobs through the job runner -----
    @staticmethod
    def _jobs_module():
        try:
            import job_runner
            return job_runner
        except Exception:
            return None

    def _jobs_base(self):
        return self.jobs.BASE

    def _job_result(self, base, jid, t0=None):
        f = base / "done" / (jid + ".json")
        if not f.exists():
            state = "running" if (base / "running" / (jid + ".json")).exists() else "queued" if (base / "queue" / (jid + ".json")).exists() else "unknown id"
            return {"id": jid, "state": state}
        r = json.loads(f.read_text(encoding="utf-8"))
        out = {"id": jid, "job": r.get("job"), "state": "finished", "status": r.get("status"), "exit_code": r.get("exit_code"), "started": r.get("started"), "finished": r.get("finished"), "log_tail": (r.get("tail") or [])[-25:]}
        files = []
        if t0 is None and r.get("started"):
            try:
                import datetime as _dt
                t0 = _dt.datetime.fromisoformat(r["started"]).timestamp()
            except Exception:
                t0 = None
        outdir = base / "outputs"
        if outdir.exists() and t0 and r.get("status") == "ok":
            for p in sorted(outdir.glob("*")):
                if p.is_file() and not p.name.endswith(".json") and p.stat().st_mtime >= t0 - 2:
                    self.files.append((str(p), p.name)); files.append(p.name)
        jd = (self.jobs.JOBS.get(r.get("job")) or {}) if self.jobs else {}
        if jd.get("out") and r.get("status") == "ok":     # jobs that write their own folder (for example the SIA review in SIA_feedbacks\\refresh_<date>)
            import datetime as _dt
            folder = pathlib.Path(str(jd["out"]).replace("{date}", _dt.date.today().strftime("%Y%m%d")))
            if folder.exists():
                for p in sorted(folder.glob("*")):
                    if p.is_file() and p.suffix.lower() in (".xlsx", ".pptx", ".html", ".md", ".png", ".docx") and (t0 is None or p.stat().st_mtime >= t0 - 2):
                        self.files.append((str(p), p.name)); files.append(p.name)
            if jd.get("charts") and folder.exists() and (folder / "charts").exists():     # single-chart jobs: the PNG of the chart(s) made
                for p in sorted((folder / "charts").glob("*.png")):
                    if t0 is None or p.stat().st_mtime >= t0 - 2:
                        self.files.append((str(p), p.name)); files.append(p.name)
        if files:
            out["files_ready_to_download"] = files
        return out

    def _run_job(self, a):
        import time, datetime
        if not self.jobs:
            return {"error": "pipeline jobs are only available on the owner's computer (the page started from the agent repository with the job runner)"}
        job, flags = a.get("job"), [str(x) for x in (a.get("flags") or [])]
        if job not in self.jobs.JOBS and job not in self.jobs.CHAINS:
            return {"error": "unknown job; jobs: " + ", ".join(sorted(self.jobs.JOBS) + sorted(self.jobs.CHAINS))}
        if job == "weekly_deck" and "--editable" not in flags and wants_editable(getattr(self, "_user_text", "")):
            flags.append("--editable")                    # the owner asked for editable slides: the flag is added even when the model leaves it out (13 Dec: the job now builds BOTH decks anyway)
        elif job == "weekly_deck" and "--pictures" not in flags and "--editable-only" not in flags and _EDIT_NO.search(getattr(self, "_user_text", "") or ""):
            flags.append("--pictures")                    # "not editable" / "pictures are fine": picture deck only
        if any(f.split("=")[0] in SP_FLAGS or f.startswith("--sharepoint") for f in flags) and not a.get("user_confirmed_sharepoint"):
            return {"error": "a SharePoint upload needs the user's explicit yes in their own message; ask them, then call again with user_confirmed_sharepoint=true"}
        if job in CONFIRM_JOBS and not a.get("user_confirmed_refresh"):
            return {"state": "needs_confirmation", "job": job, "message": "Not started. Ask the user to confirm, in one short question: this will " + (
                "download the lookup, GPEI scopes, Admin, LQAS and IM files from SharePoint, rebuild scope_.csv, the .rds inputs and the shapefiles, update the assistant copies, then commit and push ONLY the refreshed AFRO-Dash input files to GitHub (nothing is uploaded to SharePoint); it takes several minutes." if job == "refresh_dash_inputs" else
                "commit and push ONLY the refreshed AFRO-Dash input files (input rds, the LQAS snapshot csv, assistant_py data rds) to GitHub.") +
                " After the user's own yes, call run_job again with user_confirmed_refresh=true."}
        if job in FRESH_JOBS and not a.get("data_freshness_ack"):
            old_in = self._stale_inputs()
            if old_in:
                return {"state": "needs_decision", "job": job, "message": "Not started: the dashboard inputs this job reads are older than %g hours (%s). Tell the user and ask ONE question: refresh them first with refresh_dash_inputs (downloads Admin, LQAS, IM from SharePoint, rebuilds, pushes the input files to GitHub; several minutes) so the result uses the most recent data, or build now with the current data. If they choose refresh, run refresh_dash_inputs (after their yes), then this job. If they choose the current data, call run_job again with data_freshness_ack=true." % (FRESH_HOURS, "; ".join(old_in))}
        base = self._jobs_base()
        (base / "queue").mkdir(parents=True, exist_ok=True)
        t0 = time.time()
        # the runner is started here when none is working: the owner has nothing to launch (it stops by itself after 30 idle minutes)
        runner = self.jobs.ensure_runner() if hasattr(self.jobs, "ensure_runner") else "unknown"
        if runner.startswith("failed"):
            return {"state": "not started", "message": "the job runner could not be started from the chat (%s). Ask the owner to run: python tools/job_runner.py" % runner}
        jid = None
        for st in ("queue", "running"):                # the same job with the same flags already waiting or running: attach to it, never run it twice
            for f in sorted((base / st).glob("*.json")) if (base / st).exists() else []:
                try:
                    q = json.loads(f.read_text(encoding="utf-8"))
                except Exception:
                    continue
                if q.get("job") == job and sorted(q.get("flags") or []) == sorted(flags):
                    jid = f.stem; break
            if jid:
                break
        if not jid:
            jid = "%s_%s" % (datetime.datetime.now().strftime("%Y%m%d-%H%M%S-%f"), job)
            (base / "queue" / (jid + ".json")).write_text(json.dumps({"id": jid, "job": job, "flags": flags, "by": "assistant"}), encoding="utf-8")
        wait = min(int(a.get("wait_seconds") or 300), 900)
        while time.time() - t0 < wait:
            time.sleep(4)
            r = self._job_result(base, jid, t0)
            if r["state"] == "finished":
                return r
            if r["state"] == "queued" and time.time() - t0 > 25 and not self.jobs.runner_alive():
                return {"id": jid, "state": "queued", "message": "the job runner stopped answering: the job stays queued. Ask the owner to run: python tools/job_runner.py (it starts the job at once)"}
        return {"id": jid, "state": "running", "message": "still running after %d s: tell the user it is running and to ask for the status later" % wait}

    def _stale_inputs(self):
        """Dashboard inputs older than FRESH_HOURS, as 'name 2.3 days'. Only the files a refresh replaces (admin, LQAS, scope); IM follows its own workflow."""
        import time
        out = []
        inp = self.jobs.ROOT / "AFRO-Dash" / "input"
        for name in ("AFRO_admin_data.rds", "AFRO_LQAS_data_c.rds", "Scope.rds"):
            f = inp / name
            try:
                h = (time.time() - f.stat().st_mtime) / 3600
            except OSError:
                out.append("%s missing" % name); continue
            if h > FRESH_HOURS:
                out.append("%s %.1f days old" % (name, h / 24) if h >= 48 else "%s %.0f hours old" % (name, h))
        return out

    def _job_status(self, a):
        if not self.jobs:
            return {"error": "pipeline jobs are only available on the owner's computer"}
        base = self._jobs_base()
        jid = a.get("id")
        if not jid:
            allj = sorted(list((base / "done").glob("*.json")) + list((base / "running").glob("*.json")) + list((base / "queue").glob("*.json")), key=lambda p: p.name)
            if not allj:
                return {"error": "no job yet"}
            jid = allj[-1].stem
        return self._job_result(base, jid, None)

    def _find_settlement(self, a):
        import settlement_tools as st
        if "settlement" not in self.engine.ds or not self.engine.available("settlement"):
            return {"error": "the settlement files (AFRO-Dash/input/<form id>.csv.gz) are not available in this installation"}
        df = self.engine.load("settlement")[0]
        cands = st.search_places(df, a.get("name", ""), a.get("country"), a.get("district"), a.get("province"), limit=10)
        if not cands:
            return {"found": False, "message": "no place of this name in the settlement files%s: check the spelling, or give the country; places without any missed child are not in the files" % (" of " + a["country"] if a.get("country") else "")}
        numbered = [dict(number=i + 1, **c) for i, c in enumerate(cands)]
        exact = [c for c in cands if c["match"] == "exact name"]
        pick = a.get("pick")
        if pick:
            if not 1 <= int(pick) <= len(cands):
                return {"error": "pick must be between 1 and %d" % len(cands), "candidates": numbered}
            chosen = cands[int(pick) - 1]
        elif len(cands) == 1:
            chosen = cands[0]
        elif len(exact) == 1:
            chosen = exact[0]
        else:
            return {"resolved": False, "message": "several places match: ask the user which one (country and district), then call again with `pick`", "candidates": numbered}
        prof = st.profile(df, chosen["country"], chosen["district"], chosen["place"], chosen["province"])
        out = {"resolved": True, "other_candidates": [c for c in numbered if c["place"] != chosen["place"] or c["district"] != chosen["district"]][:6], "profile": prof,
               "warnings": ["Only monitor routes that found at least one missed child are in the files: there is no coverage rate or denominator for a settlement.",
                            "Routes with GPS outside the country, over 100 children on one route or longer than 5 km are left out (routes_left_out says how many)."] + ([prof["note"]] if prof and prof.get("note") else [])}
        if a.get("map") and prof and prof.get("routes_used"):
            from map_tools import rscript, boundaries_dir, MapError
            import tempfile
            R = rscript()
            if not R:
                out["map_error"] = "R is not installed on this computer: maps need Rscript"
            else:
                try:
                    png, info = st.render_place_map(df, chosen["country"], chosen["district"], chosen["place"], os.path.join(tempfile.mkdtemp(prefix="sia_place_"), "place.png"), boundaries_dir(self.engine), R, chosen["province"])
                    self.images.append(open(png, "rb").read())
                    out["map_created"] = True
                    out["district_by_gps"] = info.get("district_by_gps"); out["province_by_gps"] = info.get("province_by_gps")
                    if info.get("district_by_gps") and chosen["district"] == "NOT RECORDED":
                        out["warnings"].append("The form does not record the district of this place; the district %s is read from the GPS position on the AFRO-Dash boundaries." % info["district_by_gps"])
                except (MapError, RuntimeError) as e:
                    out["map_error"] = str(e)
        return out

    # ----- one question -----
    def _kw(self, messages, vision=False):
        return dict(max_tokens=900, messages=messages) if vision else dict(max_tokens=1500, system=self.system, tools=self.tools, messages=messages)

    def read_attachments(self, attachments):
        """Images attached to a question -> the text the model reads from them (transcript + a short description). attachments: list of (media_type, base64). Never data from the catalogue."""
        parts = []
        for i, (mt, b64) in enumerate(list(attachments or [])[:3], 1):
            r = self._create_with_fallback([{"role": "user", "content": [
                {"type": "image", "source": {"type": "base64", "media_type": mt, "data": b64}},
                {"type": "text", "text": "Transcribe every piece of text in this image exactly as written, keeping the line order. Say which text is highlighted or marked. Then, in at most 4 short lines, describe any chart, table or map it contains. No analysis, no opinion."}]}], vision=True)
            parts.append("[Attached image %d, read by the assistant (the user's own material, NOT data from the catalogue):\n%s\n]" % (i, "".join(getattr(b, "text", "") for b in r.content if getattr(b, "type", "") == "text").strip()))
        return "\n\n".join(parts)

    def _unsupported_figure(self, text):
        """A figure in the reply that is neither backed by a tool result (checked by the caller) nor written in the attached image."""
        img = getattr(self, "image_text", "") or ""
        return any(m.group(0) not in img for m in FIGURE.finditer(text))

    def _create_with_fallback(self, messages, vision=False):
        """messages.create with the session model; when the API says the model does not exist (retired), try the fallback models once and keep the one that answers."""
        try:
            return self.client.messages.create(model=self.model, **self._kw(messages, vision))
        except Exception as e:
            txt = str(e).lower()
            if not ("not_found" in txt and "model" in txt) and "404" not in txt:
                raise
            last = e
            for m in FALLBACK_MODELS:
                if m == self.model:
                    continue
                try:
                    r = self.client.messages.create(model=m, **self._kw(messages, vision))
                    print("model %s not available (%s): now using %s" % (self.model, str(e)[:80], m), flush=True)
                    self.model = m
                    return r
                except Exception as e2:
                    last = e2
            raise last

    def ask(self, user_text, history=None, attachments=None):
        """Returns (reply, history, calls). Charts drawn during the question are in self.images (PNG bytes). history is the list of messages to send back with the next question."""
        self.images = []
        self.files = []
        self.image_text = ""
        if attachments:                                   # the images are read once; the conversation keeps only their text
            self.image_text = self.read_attachments(attachments)
            user_text = (user_text.strip() or "Read the attached image and tell me what it asks.") + "\n\n" + self.image_text
        self._user_text = user_text                       # the words of THIS question (used to catch "editable" even if the model forgets the flag)
        msgs = list(history or []) + [{"role": "user", "content": user_text}]
        calls, retried, text, extra = [], False, "", []
        for _ in range(self.max_steps):
            r = self._create_with_fallback(msgs + extra)
            uses = [b for b in r.content if getattr(b, "type", "") == "tool_use"]
            text = "".join(getattr(b, "text", "") for b in r.content if getattr(b, "type", "") == "text").strip()
            if not uses:
                if self._unsupported_figure(text) and not _supported(msgs) and not retried:  # a figure with no tool result anywhere in the conversation: ask once, without keeping the exchange in the history
                    retried = True
                    extra = [{"role": "assistant", "content": r.content}, {"role": "user", "content": NUDGE}]
                    continue
                msgs.append({"role": "assistant", "content": r.content})
                break
            extra = []
            msgs.append({"role": "assistant", "content": r.content})
            results = []
            for b in uses:
                res = self.dispatch(b.name, dict(b.input))
                calls.append({"tool": b.name, "input": dict(b.input), "error": res.startswith('{"error"')})
                results.append({"type": "tool_result", "tool_use_id": b.id, "content": res})
            msgs.append({"role": "user", "content": results})
        else:
            text = text or "I could not finish this question within the allowed steps."
        if self._unsupported_figure(text) and not _supported(msgs):
            text = "[Unverified: no data tool result supports the figure below]\n\n" + text
        return text, msgs, calls


def trail(calls):
    """One line per tool call, for the page and the logs."""
    out = []
    for c in calls:
        if c["tool"] in ("run_job", "job_status", "make_footprint_map", "make_polio_timeline"):
            i = c["input"]
            out.append("%s %s%s" % (c["tool"].replace("_", " "), i.get("job") or i.get("id") or i.get("place") or i.get("country") or "", "  [error]" if c["error"] else ""))
        elif c["tool"] == "find_settlement":
            i = c["input"]
            out.append("settlement %s%s%s" % (i.get("name", ""), (" (%s)" % ", ".join(str(i[k]) for k in ("district", "country") if i.get(k))) if (i.get("district") or i.get("country")) else "", "  [error]" if c["error"] else ""))
        elif c["tool"] in ("query_data", "make_chart", "make_map"):
            i = c["input"]
            f = ", ".join("%s=%s" % (k, v) for k, v in i.items() if k not in ("dataset", "metric") and v not in (None, "", [], {}))
            out.append("%s%s.%s%s%s" % ({"make_chart": "chart ", "make_map": "map "}.get(c["tool"], ""), i.get("dataset"), i.get("metric"), (" (" + f + ")") if f else "", "  [error]" if c["error"] else ""))
        else:
            out.append(c["tool"] + (" " + str(c["input"].get("dataset", "")) if c["input"].get("dataset") else ""))
    return out
