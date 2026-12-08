"""Read the SIA executive review for the chat agent: any sheet, any chart, and the standards behind the scores.   Author: Gorgui Ba Toure

The review itself is built by SIA_executive_review/sia_executive_review.R (jobs sia_review, sia_pending, sia_chart). The R script is the ONE place where the
figures are defined; this module never recomputes them. It finds the newest output in SIA_feedbacks, reads one sheet (filtered by country, campaign, round,
period, any column), offers it as a one-sheet download, serves a chart, and always says how old the figures are and what they were built on.

Aggregated outputs only: the sheets hold rounds, countries, districts counts and (Pending_admin_districts, District_flags) district names of the review, as the
workbook does; the chat applies the same privacy rules as for every other tool.
"""
import datetime
import json
import re
import unicodedata
import warnings
from pathlib import Path

warnings.filterwarnings("ignore", module="openpyxl")     # "extension is not supported": the workbook is only read

HERE = Path(__file__).resolve().parent
STANDARDS_FILE = HERE.parent / "catalog" / "review_standards.json"


class ReviewError(Exception):
    pass


# what each sheet is, in the words of the review (group, meaning, uses the scoring standards?)
SHEETS = {
    "README": ("Overview", "title, period, files used, how the score is built", False),
    "Reading_notes": ("Overview", "how to read the review: standards, coverage, LQAS, what is not included", False),
    "Data_as_of": ("Overview", "run date, period, the files used and the end date of the admin and LQAS data (new runs only)", False),
    "Standards": ("Overview", "the settings (standards, bands, day limits) used for this run: working defaults", True),
    "Indicators": ("Overview", "the scored indicators with pillar and standard", True),
    "Country_summary": ("Country view", "one row per country: latest score, band, risk, trend, segment, indicators not met", True),
    "Chart_by_round": ("Country view", "country and round against the five standards plus children vaccinated (the data behind the by-round chart)", True),
    "Summary_by_country": ("Country view", "one row per country: target, vaccinated, IM districts at 95%+, LQAS accepted, timeliness; NID and sNID", True),
    "Segments": ("Country view", "support groups (intensive support, active watch, ...) with countries and the action", True),
    "Decisions": ("Country view", "actions with owner, timeline and proof", True),
    "Campaign_scores": ("Scores", "one row per campaign round: status, score, indicators met", True),
    "Indicator_results": ("Scores", "one row per round and indicator: value, standard, met or not", True),
    "Indicators_by_round": ("Scores", "one row per round: admin vaccinated, LQAS conducted, IM districts at 95%, results", True),
    "By_indicator_period": ("Scores", "share of campaigns meeting each indicator by quarter", True),
    "By_pillar_period": ("Scores", "share of indicator results met by pillar and quarter", True),
    "Campaign_calendar": ("Scores", "rounds counted by quarter and whether they are counted on the LQAS slide", False),
    "Pending_admin_data": ("Pending admin data", "rounds with districts still without an admin record (Due / Not due is on Pending_admin_slide)", True),
    "Pending_admin_districts": ("Pending admin data", "the districts still pending in partly received rounds", False),
    "Virus_by_country": ("Virus detections", "outbreak countries (last 12 months of the virus file): detections, human and environmental, covered by 2 or more rounds, by 1 round, not covered, district not found, covered %, latest score beside it (shown, not scored)", False),
    "Pending_admin_slide": ("Pending admin data", "the pending rounds as on the slide: start date, days, Due or Not due, districts pending", True),
    "Pending_name_matches": ("Pending admin data", "scope districts matched to admin district names (and how)", False),
    "Not_conducted_rounds": ("Pending admin data", "rounds of the scope on hold or overdue with nothing in admin, LQAS or IM", False),
    "Data_completeness": ("Completeness", "per round: admin, IM and LQAS found, share of admin districts complete", False),
    "Report_date_fixes": ("Completeness", "admin report dates corrected (wrong year), by round", False),
    "Data_quality": ("Completeness", "record counts and quality measures of the admin file", False),
    "District_flags": ("Completeness", "districts with a missing or implausible target or vaccinated figure", False),
    "Campaign_geography": ("Geography and IM", "NID or sNID from the provinces that took part", False),
    "IM_awareness_vs_coverage": ("Geography and IM", "district awareness against IM coverage, quadrant", False),
    "LQAS_passed_all": ("LQAS", "LQAS districts and campaigns passed, by quarter", True),
    "LQAS_by_campaign": ("LQAS", "per campaign: LQAS districts, districts passed, accepted or not", True),
    "LQAS_passed_zoom": ("LQAS", "the same for the countries of the zoom chart", True),
    "LQAS_not_matched": ("LQAS", "LQAS lots that could not be linked to a campaign round", False),
}

CHARTS = {
    "01": ("01_ranking_latest_score", "ranking of countries by latest score"),
    "02": ("02_trajectories", "score trajectories by country"),
    "03": ("03_indicators_by_period", "indicators met by pillar and quarter"),
    "04": ("04", "indicator heat map by country and by round (04_, 04b_, 04c_ files)"),
    "05": ("05_data_quality", "data quality"),
    "06": ("06_lqas_passed_all", "LQAS districts passed, all countries by quarter"),
    "07": ("07_lqas_passed_zoom", "LQAS districts passed, countries of the zoom"),
    "08": ("08_refusals_lq4", "refusals (LQ4)"),
    "09": ("09_im_social_mobilisation_vs_coverage", "IM awareness against coverage"),
    "10": ("10_support_groups_matrix", "support groups matrix"),
    "11": ("11_pending_admin_table", "the 'Admin data pending' table: rounds with districts pending, Due or Not due, bar = share of the round's districts still pending"),
    "13": ("13_virus_timeline", "one provincial timeline per outbreak country (a file per country, 13_virus_timeline_<country>.png): dots = virus detections by onset date, lines = round starts by province and vaccine (bOPV, nOPV2, nOPV2 + bOPV), one panel per year; shown beside the scores, not scored"),
    "12": ("12_virus_detections_coverage", "virus detections in outbreak countries (cVDPV or wild, last 12 months of the virus file) and whether a round of the right vaccine followed in the district: covered by 2 or more rounds, by 1 round, not covered, district not found; shown beside the scores, not scored"),
}
CHART_ALIASES = {"pending": "11", "pending table": "11", "pending admin": "11", "admin data pending": "11", "ranking": "01", "trajectories": "02", "trend": "02", "pillar": "03", "heatmap": "04",
                 "heat map": "04", "by round": "04", "data quality": "05", "lqas": "06", "lqas zoom": "07", "refusals": "08", "im": "09", "segments": "10", "support groups": "10", "provincial": "13", "timeline": "13", "virus timeline": "13", "by province": "13", "province timeline": "13", "virus": "12", "virus coverage": "12", "virus detections": "12", "polio virus": "12", "outbreak": "12"}

MAX_ROWS = 60
INPUT_FILES = ("AFRO_admin_data.rds", "AFRO_LQAS_data_c.rds", "Scope.rds", "AFRO_IM_data.rds")


def _key(s):
    s = unicodedata.normalize("NFKD", str(s)).encode("ascii", "ignore").decode().upper()
    return re.sub(r"[^A-Z0-9]+", "", s)


def _country(s):
    k = _key(s)
    if k in ("DRC", "DRCONGO", "RDC", "RDCONGO", "DEMOCRATICREPUBLICOFCONGO") or ("DEMOCRATIC" in k and "CONGO" in k):
        return "DRC"
    if k == "CAR" or "CENTRALAFRICAN" in k:
        return "CAR"
    if "IVOIRE" in k:
        return "COTEDIVOIRE"
    if "TANZANIA" in k:
        return "TANZANIA"
    if k.startswith("GUINEABISSAU"):
        return "GUINEABISSAU"
    return k


def _round_no(s):
    m = re.search(r"\d+", str(s))
    return int(m.group()) if m else None


def _iso(v):
    if isinstance(v, datetime.datetime):
        return v.strftime("%Y-%m-%d") if (v.hour, v.minute, v.second) == (0, 0, 0) else v.strftime("%Y-%m-%d %H:%M")
    if isinstance(v, datetime.date):
        return v.isoformat()
    if isinstance(v, float):
        if v != v:
            return None
        return int(v) if v == int(v) and abs(v) < 1e15 else round(v, 2)
    return v


class Review:
    """The review outputs of one installation. `feedbacks` is the SIA_feedbacks folder; `inputs` the AFRO-Dash/input folder (to tell whether the figures are older than the data)."""

    def __init__(self, feedbacks, inputs=None, work_dir=None):
        self.feedbacks = Path(feedbacks)
        self.inputs = Path(inputs) if inputs else None
        self.work = Path(work_dir) if work_dir else None

    # ----- what exists -----
    def runs(self):
        """Output folders of the review, newest first: refresh_<date> (full), pending_<date> (pending only), charts_<date> (single charts)."""
        out = []
        if not self.feedbacks.exists():
            return out
        for d in self.feedbacks.iterdir():
            m = re.match(r"(refresh|pending|charts)_(\d{8})", d.name)
            if d.is_dir() and m:
                files = [p for p in d.rglob("*") if p.is_file()]
                saved = max((p.stat().st_mtime for p in files), default=d.stat().st_mtime)
                # the folder name carries the build date; the file time is used only when it is on that day (a copied file keeps the copy time)
                day = datetime.datetime.strptime(m.group(2), "%Y%m%d")
                built = saved if datetime.datetime.fromtimestamp(saved).date() == day.date() else day.replace(hour=23, minute=59).timestamp()
                out.append({"folder": d, "kind": m.group(1), "date": m.group(2), "built": built})
        return sorted(out, key=lambda r: (r["date"], r["built"]), reverse=True)

    def _workbooks(self):
        for r in self.runs():
            for name in ("SIA_review_results.xlsx", "SIA_pending_admin.xlsx"):
                p = r["folder"] / name
                if p.exists():
                    yield r, p

    @staticmethod
    def _sheetnames(path):
        import openpyxl
        wb = openpyxl.load_workbook(str(path), read_only=True, data_only=True)
        try:
            return list(wb.sheetnames)
        finally:
            wb.close()

    def locate(self, sheet=None):
        """Newest workbook that holds the sheet (the newest workbook when no sheet is named)."""
        for r, p in self._workbooks():
            if sheet is None:
                return r, p
            try:
                if sheet in self._sheetnames(p):
                    return r, p
            except Exception:
                continue
        raise ReviewError("no review workbook holds %s%s: run the review first (job sia_review, or sia_pending for the pending sheets)" % (sheet or "any sheet", " in " + str(self.feedbacks)))

    def sheet_list(self):
        have = {}
        for r, p in self._workbooks():
            try:
                for s in self._sheetnames(p):
                    have.setdefault(s, (r, p))
            except Exception:
                continue
        rows = []
        for name, (grp, what, _) in SHEETS.items():
            h = have.get(name)
            rows.append({"sheet": name, "group": grp, "what": what, "available": bool(h), "built": self._when(h[0]["built"]) if h else None, "run": h[0]["folder"].name if h else None})
        for name, (r, p) in have.items():
            if name not in SHEETS:
                rows.append({"sheet": name, "group": "Other", "what": "", "available": True, "built": self._when(r["built"]), "run": r["folder"].name})
        return rows

    @staticmethod
    def _when(ts):
        return datetime.datetime.fromtimestamp(ts).strftime("%Y-%m-%d %H:%M")

    # ----- one sheet -----
    @staticmethod
    def _grid(path, sheet):
        import openpyxl
        wb = openpyxl.load_workbook(str(path), read_only=True, data_only=True)    # read-only: tolerates a workbook whose drawing part is missing
        try:
            ws = wb[sheet]
            try:
                ws.reset_dimensions()
            except Exception:
                pass
            rows = [list(r) for r in ws.iter_rows(values_only=True)]
        finally:
            wb.close()
        rows = [r for r in rows if any(c is not None and str(c).strip() != "" for c in r)]
        width = max((max([i for i, c in enumerate(r) if c is not None and str(c).strip() != ""] + [-1]) + 1 for r in rows), default=0)
        return [r[:width] + [None] * (width - len(r)) for r in rows]

    @staticmethod
    def _table(grid):
        """-> (header list, data rows, notes). The header is the first row of text cells that is nearly as wide as the sheet; rows that fill less than a third of it are notes."""
        if not grid:
            return [], [], []
        fill = [sum(1 for c in r if c is not None and str(c).strip() != "") for r in grid]
        wmax = max(fill[:40])
        hi = next((i for i, r in enumerate(grid[:12]) if fill[i] >= max(2, 0.6 * wmax) and all(isinstance(c, str) for c in r if c is not None)), 0)
        head = [re.sub(r"\s+", " ", str(c)).strip() if c is not None else "" for c in grid[hi]]
        seen, cols = {}, []
        for i, h in enumerate(head):
            h = h or "col%d" % (i + 1)
            seen[h] = seen.get(h, 0) + 1
            cols.append(h if seen[h] == 1 else "%s (%d)" % (h, seen[h]))
        body, notes = [], [str(c) for r in grid[:hi] for c in r if c is not None]
        for r in grid[hi + 1:]:
            n = sum(1 for c in r if c is not None and str(c).strip() != "")
            if n < max(2, len(cols) / 3.0) and len(cols) > 3:
                notes += [str(c) for c in r if c is not None]
            else:
                body.append(r)
        return cols, body, notes

    @staticmethod
    def _find_col(cols, *starts):
        for s in starts:
            for c in cols:
                if c.lower().startswith(s):
                    return c
        return None

    def read(self, sheet, country=None, campaign=None, round=None, period=None, text=None, filters=None, columns=None, sort_by=None, descending=False, limit=None, export=False):
        run, path = self.locate(sheet)
        cols, body, notes = self._table(self._grid(path, sheet))
        idx = {c: i for i, c in enumerate(cols)}
        rows = [dict(zip(cols, [_iso(v) for v in r])) for r in body]
        applied = []

        def keep(pred, label):
            nonlocal rows
            rows = [r for r in rows if pred(r)]
            applied.append(label)

        if country:
            ccol = self._find_col(cols, "country")
            if not ccol:
                raise ReviewError("the sheet %s has no Country column: columns are %s" % (sheet, cols))
            want = {_country(x) for x in ([country] if isinstance(country, str) else country)}
            keep(lambda r: _country(str(r.get(ccol) or "").split(" · ")[0]) in want, "country=%s" % country)
        if campaign:
            ccol = self._find_col(cols, "campaign", "response")
            if not ccol:
                raise ReviewError("the sheet %s has no campaign column" % sheet)
            keep(lambda r: _key(campaign) in _key(r.get(ccol) or ""), "campaign~%s" % campaign)
        if round is not None and str(round) != "":
            rcol = self._find_col(cols, "round number", "round")
            if rcol:
                n = _round_no(round)
                keep(lambda r: _round_no(r.get(rcol)) == n, "round=%s" % round)
            else:                       # Chart_by_round: "Angola · Rnd1"
                ccol = self._find_col(cols, "country")
                n = _round_no(round)
                keep(lambda r: _round_no(str(r.get(ccol) or "").split(" · ")[-1]) == n, "round=%s" % round)
        if period:
            pcol = self._find_col(cols, "period", "quarter")
            if not pcol:
                raise ReviewError("the sheet %s has no Period column" % sheet)
            keep(lambda r: _key(period) in _key(r.get(pcol) or ""), "period=%s" % period)
        for c, v in (filters or {}).items():
            col = next((k for k in cols if k.lower() == str(c).lower()), None) or next((k for k in cols if str(c).lower() in k.lower()), None)
            if not col:
                raise ReviewError("no column %r in %s: columns are %s" % (c, sheet, cols))
            m = re.match(r"^\s*(>=|<=|>|<|=)\s*(-?\d+(?:\.\d+)?)\s*$", str(v))
            if m:
                op, num = m.group(1), float(m.group(2))
                f = {">=": lambda a: a >= num, "<=": lambda a: a <= num, ">": lambda a: a > num, "<": lambda a: a < num, "=": lambda a: a == num}[op]
                keep(lambda r, col=col, f=f: isinstance(r.get(col), (int, float)) and f(r[col]), "%s %s" % (col, v))
            else:
                vs = v if isinstance(v, list) else [v]
                keep(lambda r, col=col, vs=vs: any(_key(x) in _key(r.get(col) if r.get(col) is not None else "") for x in vs), "%s~%s" % (col, v))
        if text:
            keep(lambda r: _key(text) in _key(" ".join(str(x) for x in r.values() if x is not None)), "text~%s" % text)
        if sort_by:
            col = next((k for k in cols if k.lower() == sort_by.lower()), None) or next((k for k in cols if sort_by.lower() in k.lower()), None)
            if not col:
                raise ReviewError("no column %r to sort by" % sort_by)
            rows.sort(key=lambda r: (r.get(col) is None, r.get(col) if isinstance(r.get(col), (int, float)) else str(r.get(col))), reverse=bool(descending))
        sel = [c for c in (columns or []) if c in idx] or cols
        total = len(rows)
        shown = rows[: max(1, min(int(limit or MAX_ROWS), MAX_ROWS))]
        out = {"sheet": sheet, "columns": sel, "rows_total": total, "rows_shown": len(shown), "filters_applied": applied,
               "rows": [{c: r.get(c) for c in sel} for r in shown], "notes": notes[:4], "source": self.stamp(run, path, sheet)}
        if total > len(shown):
            out["warning"] = "Only the first %d of %d rows are shown here; the full filtered sheet is offered as a download." % (len(shown), total)
        if export and self.work is not None:
            out["export_path"] = str(self._export(sheet, sel, rows, out["source"], applied))
        return out

    def _export(self, sheet, cols, rows, stamp, applied):
        import openpyxl
        from openpyxl.styles import Font, PatternFill, Alignment
        self.work.mkdir(parents=True, exist_ok=True)
        slug = re.sub(r"[^A-Za-z0-9]+", "_", sheet + "_" + "_".join(applied))[:70].strip("_")
        path = self.work / ("review_%s.xlsx" % slug)
        wb = openpyxl.Workbook()
        ws = wb.active
        ws.title = sheet[:31]
        ws.append(cols)
        for c in ws[1]:
            c.font, c.fill, c.alignment = Font(name="Arial", bold=True, color="FFFFFF"), PatternFill("solid", fgColor="14454F"), Alignment(wrap_text=True, vertical="center")
        for r in rows:
            ws.append([r.get(c) for c in cols])
        ws.freeze_panes = "A2"
        ws.auto_filter.ref = ws.dimensions
        for i, c in enumerate(cols, 1):
            w = max([len(str(c))] + [len(str(r.get(c) if r.get(c) is not None else "")) for r in rows[:200]])
            ws.column_dimensions[openpyxl.utils.get_column_letter(i)].width = min(60, max(9, w + 2))
        ab = wb.create_sheet("About")
        for k, v in [("Sheet", sheet), ("Filters", "; ".join(applied) or "none"), ("Rows", len(rows))] + list(stamp.items()):
            ab.append([str(k), json.dumps(v, ensure_ascii=False) if isinstance(v, (dict, list)) else v])
        ab.column_dimensions["A"].width = 26
        ab.column_dimensions["B"].width = 100
        wb.save(str(path))
        return path

    # ----- how old, built on what -----
    def stamp(self, run, path, sheet=None):
        built = run["built"]
        age = (datetime.datetime.now().timestamp() - built) / 86400.0
        s = {"file": "%s/%s" % (run["folder"].name, Path(path).name), "built": self._when(built), "age_days": round(age, 1),
             "run_mode": {"refresh": "full review", "pending": "pending only", "charts": "single charts"}[run["kind"]]}
        try:
            names = self._sheetnames(path)
            if "Data_as_of" in names:
                kv = {r[0]: r[1] for r in self._grid(path, "Data_as_of")[1:] if len(r) > 1}
                s.update({"admin_records_end": kv.get("Admin records end"), "lqas_results_end": kv.get("LQAS results end"), "period": kv.get("Period"), "inputs_when_built": kv.get("Admin file saved"), "ops_newest_admin_file": kv.get("Newest country submission seen by the Operations Center") or kv.get("Newest admin file seen by the Operations Center")})
            elif "README" in names:
                kv = {r[0]: r[1] for r in self._grid(path, "README")[1:] if len(r) > 1}
                s.update({"period": kv.get("Period"), "lqas_results_end": _iso(kv.get("LQAS data end")),
                          "admin_records_end": "not recorded in this workbook (it was built before the Data_as_of sheet existed)"})
        except Exception:
            pass
        newest = self._inputs_newest()
        if newest is not None:
            s["inputs_refreshed"] = self._when(newest)
            if newest > built + 60:
                s["warning"] = ("The dashboard inputs were refreshed (%s) AFTER this was built (%s): the figures may be out of date. Say so, and offer to rebuild: job sia_pending (about 30 seconds: pending admin data, "
                                "data completeness, not-conducted rounds) or sia_review (the whole review)." % (self._when(newest), self._when(built)))
        if age > 1 and "warning" not in s:
            s["warning"] = "This was built %.1f days ago: give its date with every figure, and offer to rebuild (sia_pending or sia_review) when the user asks for the position today." % age
        if sheet and SHEETS.get(sheet, ("", "", False))[2]:
            st = Standards().summary()
            s["standards"] = st["wording"]
        return s

    def _inputs_newest(self):
        if not self.inputs or not self.inputs.exists():
            return None
        t = [(self.inputs / n).stat().st_mtime for n in INPUT_FILES if (self.inputs / n).exists()]
        return max(t) if t else None

    # ----- charts -----
    def chart_list(self):
        rows = []
        for cid, (pref, what) in CHARTS.items():
            f = self._chart_files(cid)
            rows.append({"chart": cid, "what": what, "available": bool(f), "built": self._when(f[0][0]["built"]) if f else None, "files": [p.name for _, p in f] if f else []})
        return rows

    def _chart_files(self, cid):
        """Newest run that holds the chart -> [(run, png path), ...] (chart 04 has three files)."""
        pref = CHARTS[cid][0]
        for r in self.runs():
            d = r["folder"] / "charts"
            if not d.exists():
                continue
            fs = sorted(p for p in d.glob("*.png") if (p.name.startswith(pref) if cid != "04" else re.match(r"04[a-z]?_", p.name)))
            if fs:
                return [(r, p) for p in fs]
        return []

    def chart(self, name):
        cid = str(name).strip().lower()
        if cid not in CHARTS and cid not in CHART_ALIASES:
            hit = [a for a in sorted(CHART_ALIASES, key=len, reverse=True) if a in cid.replace("-", " ").replace("_", " ")]
            if hit:
                cid = hit[0]
        cid = CHART_ALIASES.get(cid, cid)
        if re.match(r"^\d$", cid):
            cid = "0" + cid
        if cid not in CHARTS:
            m = [k for k, (_, w) in CHARTS.items() if cid in w.lower() or cid in CHARTS[k][0]]
            if len(m) != 1:
                raise ReviewError("unknown chart %r: charts are %s" % (name, ", ".join("%s (%s)" % (k, v[1][:40]) for k, v in CHARTS.items())))
            cid = m[0]
        fs = self._chart_files(cid)
        if fs and cid == "13":   # one image per outbreak country: the request has to name the country
            norm = "_" + re.sub(r"[^a-z0-9]+", "_", str(name).lower()).strip("_") + "_"
            slugs = {p.stem.replace("13_virus_timeline_", ""): (r, p) for r, p in fs}
            hit = sorted((s for s in slugs if "_" + s + "_" in norm), key=len, reverse=True)
            if not hit:
                raise ReviewError("chart 13 is one provincial timeline per outbreak country: say the country (%s)" % ", ".join(sorted(slugs)))
            fs = [slugs[hit[0]]]
        if not fs:
            raise ReviewError("chart %s (%s) is not in any review output yet: run job sia_chart with --chart=%s (single chart, about 30 seconds) or sia_review" % (cid, CHARTS[cid][1], cid))
        run = fs[0][0]
        path = next((p for _, p in fs), None)
        info = {"chart": cid, "what": CHARTS[cid][1], "files": [p.name for _, p in fs], "source": self.stamp(run, path)}
        return fs, info


# ----- standards register -----
KNOWN = {  # key -> (label, unit, used for)
    "cov_std": ("Coverage standard of a district or campaign", "%", "COV1 / coverage"),
    "cov_ceiling": ("Coverage above which a figure is implausible", "%", "data quality (implausible)"),
    "cov_low": ("Coverage under which a district counts as low", "%", "coverage"),
    "share_ge95_std": ("Share of IM districts that must reach the coverage standard", "%", "COV1"),
    "share_low_max": ("Maximum share of districts below the low-coverage limit", "%", "coverage"),
    "complete_std": ("Share of districts with both target and vaccinated figures", "%", "DQ2"),
    "implaus_max": ("Maximum share of districts with an implausible figure", "%", "DQ2"),
    "delay_max_days": ("Median days between the campaign and its report (also the Due / Not due limit of pending admin data)", "days", "DQ1, pending admin Due / Not due"),
    "report_min_share": ("Share of districts with a report date needed to judge timeliness", "%", "DQ1"),
    "lqas_pass_std": ("Share of LQAS lots (districts) that must pass", "%", "LQ2"),
    "lqas_scope_min": ("Share of the districts in scope that must have an LQAS result to count as LQAS conducted", "%", "LQ1"),
    "informed_std": ("Share of caregivers informed before the campaign", "%", "IM awareness view"),
    "noncomp_max": ("Maximum share of sampled children missed because of refusal", "%", "LQ4"),
    "lqas_grace_days": ("Days within which LQAS results are expected", "days", "LQ1"),
    "min_evaluable": ("Fewer evaluable indicators = campaign not evaluable (N/E)", "count", "score"),
    "full_evidence": ("Evaluable indicators for full evidence", "count", "score"),
    "bands": ("Score bands: below the first | second | third | at or above", "points", "band, risk"),
    "trend_tol": ("Points of change counted as no change", "points", "trend"),
    "weak_below": ("Persistently weak = below this score in both quarters", "points", "segment"),
    "change_flag": ("Points of change that count as improving or worsening", "points", "segment"),
    "min_districts": ("Minimum districts for a round to be scored", "count", "score"),
    "default_months": ("Months of data reviewed when no period is given", "months", "period"),
    "pending_days": ("Pending admin data: rounds started within this many days are listed", "days", "pending admin data"),
    "nid_min_share": ("Share of provinces that must take part for a campaign to be a NID (1 = all)", "share", "NID / sNID"),
}


def _cfg_values(script):
    """The numeric settings of CFG in the R script -> {key: value or list}."""
    text = Path(script).read_text(encoding="utf-8")
    m = re.search(r"CFG\s*<-\s*list\((.*?)\n\)\s*\n", text, re.S)
    if not m:
        raise ReviewError("the CFG block was not found in %s" % script)
    out = {}
    for line in m.group(1).split("\n"):
        line = line.split("#", 1)[0]
        mm = re.match(r"\s*(\w+)\s*=\s*(.+?),?\s*$", line)
        if not mm:
            continue
        k, v = mm.group(1), mm.group(2).strip().rstrip(",")
        if re.fullmatch(r"-?\d+(\.\d+)?", v):
            out[k] = float(v) if "." in v else int(v)
        elif re.fullmatch(r"c\(\s*-?\d+(\.\d+)?(\s*,\s*-?\d+(\.\d+)?)*\s*\)", v):
            out[k] = [float(x) if "." in x else int(x) for x in re.findall(r"-?\d+(?:\.\d+)?", v)]
    return out


class Standards:
    """Register of the review's standards and whether the technical team has confirmed them. The values are defined in the R script (CFG); this file only adds the status."""

    def __init__(self, path=STANDARDS_FILE):
        self.path = Path(path)

    def load(self):
        if not self.path.exists():
            raise ReviewError("catalog/review_standards.json is missing: run python tools/review_tools.py --update")
        return json.loads(self.path.read_text(encoding="utf-8"))

    def summary(self):
        try:
            reg = self.load()
        except ReviewError:
            return {"confirmed": 0, "total": 0, "wording": "The standards are working defaults to be confirmed by the technical team: never present them as official."}
        rows = reg["standards"]
        conf = [r for r in rows if r.get("status") == "confirmed"]
        if len(conf) == len(rows) and rows:
            w = "All standards are confirmed by the technical team (%s)." % ", ".join(sorted({"%s %s" % (r.get("confirmed_by") or "", r.get("confirmed_on") or "") for r in conf})).strip()
        elif conf:
            w = ("%d of %d standards are confirmed by the technical team; the others are working defaults (not official): the register lists which. Say so when a result depends on an unconfirmed one." % (len(conf), len(rows)))
        else:
            w = "The scores use working-default standards, not yet confirmed by the technical team: never present them as official."
        return {"confirmed": len(conf), "total": len(rows), "wording": w}

    def show(self, key=None):
        reg = self.load()
        rows = reg["standards"]
        if key:
            rows = [r for r in rows if key.lower() in r["key"].lower() or key.lower() in r["label"].lower()]
            if not rows:
                raise ReviewError("no standard named %r: keys are %s" % (key, ", ".join(r["key"] for r in reg["standards"])))
        return {"standards": rows, "summary": self.summary(), "source": reg.get("source_script"), "updated": reg.get("updated"),
                "note": "The value of each standard is defined in the review script and is what the scores use; the status says whether the technical team has confirmed it."}

    def update(self, script):
        """Rebuild the register from the R script, keeping the confirmations. A confirmed value that changed goes back to changed_after_confirmation."""
        cfg = _cfg_values(script)
        old = {r["key"]: r for r in (self.load()["standards"] if self.path.exists() else [])}
        rows = []
        for k, v in cfg.items():
            lab, unit, used = KNOWN.get(k, (k, "", ""))
            o = old.get(k, {})
            st, was = o.get("status", "working_default"), o.get("value")
            if st == "confirmed" and was != v:
                st = "changed_after_confirmation"
            rows.append({"key": k, "label": lab, "value": v, "unit": unit, "used_for": used, "status": st, "confirmed_by": o.get("confirmed_by"), "confirmed_on": o.get("confirmed_on"),
                         "source": o.get("source"), "confirmed_value": o.get("confirmed_value") if st != "confirmed" else v})
        reg = {"_about": "Standards of the SIA executive review. The value is read from CFG in the review script; status is working_default until the technical team confirms it "
                         "(python tools/review_tools.py --confirm KEY --by NAME --source DOCUMENT). The chat reports the status with every score.",
               "source_script": "SIA_executive_review/sia_executive_review.R", "updated": datetime.date.today().isoformat(), "standards": rows}
        self.path.write_text(json.dumps(reg, indent=1, ensure_ascii=False) + "\n", encoding="utf-8")
        return reg

    def confirm(self, keys, by, source, on=None):
        reg = self.load()
        hit = 0
        for r in reg["standards"]:
            if keys == ["all"] or r["key"] in keys:
                r.update(status="confirmed", confirmed_by=by, confirmed_on=on or datetime.date.today().isoformat(), source=source, confirmed_value=r["value"])
                hit += 1
        if not hit:
            raise ReviewError("no standard matches %s" % keys)
        reg["updated"] = datetime.date.today().isoformat()
        self.path.write_text(json.dumps(reg, indent=1, ensure_ascii=False) + "\n", encoding="utf-8")
        return hit

    def drift(self, script):
        """Differences between the register and the script (a changed value, a new or removed setting): [] when they agree."""
        cfg = _cfg_values(script)
        reg = {r["key"]: r for r in self.load()["standards"]}
        out = []
        for k, v in cfg.items():
            if k not in reg:
                out.append("%s is in the script (%s) but not in the register" % (k, v))
            elif reg[k]["value"] != v:
                out.append("%s: register %s, script %s" % (k, reg[k]["value"], v))
        for k in reg:
            if k not in cfg:
                out.append("%s is in the register but no longer in the script" % k)
        return out


def main(argv=None):
    import argparse
    ap = argparse.ArgumentParser(description="Register of the review standards (confirmation status)")
    ap.add_argument("--update", action="store_true", help="rebuild catalog/review_standards.json from the review script, keeping confirmations")
    ap.add_argument("--check", action="store_true", help="compare the register with the script")
    ap.add_argument("--confirm", help="comma list of keys, or all: the technical team confirmed them")
    ap.add_argument("--by"), ap.add_argument("--source"), ap.add_argument("--on")
    ap.add_argument("--script", default=str(HERE.parent.parent / "SIA_executive_review" / "sia_executive_review.R"))
    ap.add_argument("--register", default=str(STANDARDS_FILE))
    a = ap.parse_args(argv)
    st = Standards(a.register)
    if a.update:
        reg = st.update(a.script)
        print("register written: %d standards, %d confirmed" % (len(reg["standards"]), st.summary()["confirmed"]))
    if a.confirm:
        if not a.by or not a.source:
            raise SystemExit("--confirm needs --by NAME and --source DOCUMENT (who confirmed it and where it is written)")
        print("confirmed: %d" % st.confirm([x.strip() for x in a.confirm.split(",")], a.by, a.source, a.on))
    if a.check or not (a.update or a.confirm):
        d = st.drift(a.script)
        print("register agrees with the script" if not d else "DRIFT:\n  " + "\n  ".join(d))
        print(st.summary()["wording"])
        raise SystemExit(1 if d else 0)


if __name__ == "__main__":
    main()
