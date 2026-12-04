"""Mwanza assist: chat page on the SIA data (Shiny for Python, native tool calling through the catalogue engine).   Author: Gorgui Ba Toure

Run on the owner's computer:   pip install -r requirements.txt   then   set ANTHROPIC_API_KEY=...   (and SIA_CHAT_MODEL=...)   then   shiny run app.py   (agent repository: shiny run chat_app/app.py)
The model answers only through the engine (tools/catalog_engine.py): aggregated figures with unit, period and warnings; it never sees a record and writes no code.

Layout (like the Claude desktop app): chats on the left (New chat, search, Recents: open, rename, delete), the conversation in the middle, a preview panel on the right where a made file
(map, chart, slides, workbook) opens with Download / expand / close. Both side panels collapse; light and dark theme.
The chats are kept in the BROWSER of the person who uses the page (localStorage): nothing is stored on the server, each person sees only their own chats. The files made by the assistant (decks, maps) are kept
in the folder SIA_CHAT_FILES (default: _agent_jobs/chat_files next to the repositories, else the temporary folder of the computer) and removed after 30 days.

INTERNAL USE: the page has no sign-in; do not publish it publicly. Pipeline jobs (refresh, weekly deck, push) start only from a browser on the computer that runs the page (SIA_CHAT_JOBS=local, the default; "all" or "none" change this);
a colleague who opens the page from another computer gets the figures, maps and analyses but no pipeline jobs.  The public AFRO-Dash assistant is a separate decision (workflows/18, section 3d).
"""
import asyncio, os, shutil, sys, tempfile, time, uuid
from urllib.parse import quote

from shiny import App, reactive, ui

APP = os.path.dirname(os.path.abspath(__file__))
for _d in (APP, os.path.join(os.path.dirname(APP), "tools")):  # next to the modules when deployed (AFRO-Dash/assistant_py), tools/ in the agent repository
    if os.path.exists(os.path.join(_d, "assistant_core.py")):
        sys.path.insert(0, _d)
        break
from assistant_core import Assistant, trail  # noqa: E402

# The chat component of recent shiny / shinychat versions has its own attachment affordance INSIDE the input bar (paperclip, paste, drag and drop): it is used when the installed
# version has it. Older versions get the pill-style attach row below (ATTACH_HTML / ATTACH_JS).
import inspect
IMAGE_TYPES = ["image/png", "image/jpeg", "image/webp", "image/gif"]
NATIVE_ATTACH = "allow_attachments" in inspect.signature(ui.chat_ui).parameters
MAX_TURNS, MAX_TEXT = 40, 40_000   # what a reopened chat may send back to the server (its own history, from the browser of the same person)


def attachments_from(ui_in, limit_chars=6_000_000):
    """The images attached in the chat input -> [(media_type, base64)], reduced to 1568 px when Pillow is installed; None when one is too large. Other file types are ignored."""
    out = []
    for a in (getattr(ui_in, "attachments", None) or []):
        mime, url = getattr(a, "mime", ""), getattr(a, "data_url", "")
        if not str(mime).startswith("image/") or "," not in url:
            continue
        b64 = url.split(",", 1)[1]
        try:
            import base64, io
            from PIL import Image
            im = Image.open(io.BytesIO(base64.b64decode(b64))); im.load()
            if max(im.size) > 1568 or len(b64) > limit_chars:
                k = min(1.0, 1568.0 / max(im.size)); im = im.resize((max(1, int(im.width * k)), max(1, int(im.height * k))))
                buf = io.BytesIO()
                if im.mode in ("RGBA", "LA", "P"):
                    im.convert("RGBA").save(buf, "PNG"); mime = "image/png"
                else:
                    im.convert("RGB").save(buf, "JPEG", quality=88); mime = "image/jpeg"
                b64 = base64.b64encode(buf.getvalue()).decode("ascii")
        except ImportError:
            pass
        except Exception:
            pass
        if len(b64) > limit_chars:
            return None
        out.append((mime, b64))
    return out


def _files_dir():
    """Where the files made by the assistant are kept (served under /charts): SIA_CHAT_FILES, else _agent_jobs/chat_files next to the repositories, else the temporary folder."""
    env = os.environ.get("SIA_CHAT_FILES")
    if env:
        d = env
    else:
        d = None
        for up in (os.path.dirname(APP), os.path.dirname(os.path.dirname(APP))):
            root = os.path.dirname(up)
            if os.path.isdir(os.path.join(root, "_agent_jobs")):
                d = os.path.join(root, "_agent_jobs", "chat_files")
                break
        if d is None:
            d = os.path.join(tempfile.gettempdir(), "mwanza_assist_files")
    os.makedirs(d, exist_ok=True)
    return d


def _prune(folder, days=30):
    """Remove the files this page made more than `days` days ago (only its own pattern: <6 hex>_<name> and c_<10 hex>.png)."""
    import re
    limit = time.time() - days * 86400
    for n in os.listdir(folder):
        p = os.path.join(folder, n)
        try:
            if re.match(r"^([0-9a-f]{6}_.+|c_[0-9a-f]{10}\.png)$", n) and os.path.isfile(p) and os.path.getmtime(p) < limit:
                os.remove(p)
        except OSError:
            pass


CHARTS = _files_dir()  # files are served as files: the chat component strips data: images
_prune(CHARTS)

CSS = """
/* every output of the chat (maps, charts, slides previews, tables) is centred and never wider than the message: nothing is cut on the right */
shiny-chat-container, shiny-chat-messages, shiny-chat-message, .chat-message, .message-content, .shiny-chat-message-body { max-width: 100%; min-width: 0; overflow-x: hidden; }
shiny-chat-message img, .message-content img, .shiny-chat-message-body img, .markdown img { display: block; margin: 10px auto; max-width: 100% !important; width: auto; height: auto; border-radius: 6px; box-shadow: 0 1px 6px rgba(0,0,0,.25); cursor: zoom-in; }
shiny-chat-message p:has(> a[href*="charts/"]), .message-content p:has(> a[href*="charts/"]), .shiny-chat-message-body p:has(> a[href*="charts/"]) { text-align: center; margin: 4px 0 12px; }
shiny-chat-message table, .message-content table, .shiny-chat-message-body table { display: block; max-width: 100%; overflow-x: auto; margin: 8px auto; }
shiny-chat-message pre, .message-content pre, .shiny-chat-message-body pre { max-width: 100%; overflow-x: auto; }
/* the attach button of the chat input (native control of recent shinychat): a round (+) like the other chat tools, instead of the stock icon */
.shiny-chat-btn-attach { display: inline-flex !important; align-items: center; justify-content: center; width: 28px; height: 28px; padding: 0 !important; border: 0 !important; border-radius: 50% !important; background: transparent !important; color: #94a3b8 !important; box-shadow: none !important; cursor: pointer; transition: background .15s, color .15s; }
.shiny-chat-btn-attach:hover, .shiny-chat-btn-attach:focus-visible { background: #f1f5f9 !important; color: #475569 !important; }
.shiny-chat-btn-attach svg { display: none !important; }
.shiny-chat-btn-attach::before { content: "+"; font-size: 24px; font-weight: 200; line-height: 1; margin-top: -2px; }
.shiny-chat-btn-attach ~ div { text-indent: 14px; }   /* the text and the placeholder start right after the (+) (indent is inherited, the bar keeps its size) */
/* attach row: a quiet pill with a paperclip, a thumbnail chip once an image is attached, paste and drop supported */
.att-row { display: flex; align-items: center; gap: 10px; flex-wrap: wrap; margin: 2px 0 8px; min-height: 34px; }
.att-pill { display: inline-flex; align-items: center; gap: 7px; padding: 6px 13px; border: 1px solid #d0d7de; border-radius: 999px; background: #fff; color: #334155; font-size: 13px; font-weight: 500; cursor: pointer; transition: background .15s, border-color .15s, box-shadow .15s; }
.att-pill:hover { background: #f1f5f9; border-color: #94a3b8; box-shadow: 0 1px 3px rgba(15,23,42,.08); }
.att-pill svg { width: 16px; height: 16px; stroke: currentColor; fill: none; stroke-width: 1.8; stroke-linecap: round; stroke-linejoin: round; }
.att-hint { color: #94a3b8; font-size: 12px; }
.att-chip { display: inline-flex; align-items: center; gap: 8px; padding: 3px 6px 3px 3px; border: 1px solid #cbd5e1; border-radius: 10px; background: #f8fafc; max-width: 100%; }
.att-chip[hidden], .att-hint[hidden] { display: none; }
.att-chip img { width: 34px; height: 34px; object-fit: cover; border-radius: 7px; }
.att-chip .att-name { font-size: 12.5px; color: #334155; max-width: 220px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.att-chip .att-ready { font-size: 11px; color: #0f766e; background: #ccfbf1; border-radius: 999px; padding: 1px 7px; }
.att-chip button { border: 0; background: transparent; color: #64748b; font-size: 18px; line-height: 1; width: 22px; height: 22px; border-radius: 50%; cursor: pointer; }
.att-chip button:hover { background: #e2e8f0; color: #0f172a; }
body.att-drop::after { content: "Drop the image to attach it"; position: fixed; inset: 0; display: flex; align-items: center; justify-content: center; font-size: 20px; color: #0f766e; background: rgba(240,253,250,.88); border: 3px dashed #14b8a6; z-index: 9999; pointer-events: none; }
"""

LAYOUT_CSS = r"""/* ===== Mwanza assist: three panes (chats | conversation | preview), light and dark ===== */
:root { --mw-bg:#ffffff; --mw-side:#f7f7f5; --mw-panel:#f4f5f7; --mw-line:#e6e8eb; --mw-text:#1f2937; --mw-muted:#6b7280; --mw-hover:#ececE8; --mw-sel:#e6edf5; --mw-accent:#0072bc; --mw-l:272px; --mw-r:0px; }
:root[data-mw-theme="dark"] { --mw-bg:#1d1d1c; --mw-side:#252523; --mw-panel:#2b2b29; --mw-line:#3a3a37; --mw-text:#ecebe8; --mw-muted:#a09e97; --mw-hover:#30302d; --mw-sel:#38404a; --mw-accent:#5aa9e6; }
html, body { height: 100%; margin: 0; background: var(--mw-bg); color: var(--mw-text); }
body > .container-fluid, body > .bslib-page-fluid, .bslib-page-fluid { padding: 0 !important; max-width: none !important; }
.mw-shell { display: grid; grid-template-columns: var(--mw-l) minmax(0, 1fr) var(--mw-r); height: 100vh; overflow: hidden; background: var(--mw-bg); transition: grid-template-columns .22s ease; }
.mw-shell.mw-no-left { --mw-l: 0px; }
.mw-shell.mw-prev-open { --mw-r: minmax(340px, 44%); }
#mw-side { grid-column: 1; } .mw-main { grid-column: 2; } #mw-preview { grid-column: 3; }
.mw-shell.mw-expanded { grid-template-columns: var(--mw-l) 0px minmax(0, 1fr); }
.mw-shell.mw-expanded .mw-main { visibility: hidden; overflow: hidden; }
.mw-icon { width: 18px; height: 18px; stroke: currentColor; fill: none; stroke-width: 1.7; stroke-linecap: round; stroke-linejoin: round; flex: none; }
.mw-btn { display: inline-flex; align-items: center; justify-content: center; gap: 8px; border: 0; background: transparent; color: var(--mw-text); border-radius: 8px; padding: 6px 8px; cursor: pointer; font: inherit; font-size: 14px; }
.mw-btn:hover { background: var(--mw-hover); }
/* left: chats */
#mw-side { background: var(--mw-side); border-right: 1px solid var(--mw-line); display: flex; flex-direction: column; min-width: 0; overflow: hidden; }
.mw-side-in { width: 272px; display: flex; flex-direction: column; height: 100%; }
.mw-brand { display: flex; align-items: center; justify-content: space-between; padding: 12px 12px 4px; font-weight: 600; font-size: 15px; }
.mw-new { margin: 8px 12px 6px; justify-content: flex-start; padding: 9px 10px; font-weight: 500; }
.mw-search { margin: 2px 12px 8px; position: relative; }
.mw-search input { width: 100%; box-sizing: border-box; border: 1px solid var(--mw-line); background: var(--mw-bg); color: var(--mw-text); border-radius: 8px; padding: 7px 10px 7px 32px; font-size: 13.5px; outline: none; }
.mw-search input:focus { border-color: var(--mw-accent); }
.mw-search .mw-icon { position: absolute; left: 9px; top: 8px; color: var(--mw-muted); width: 16px; height: 16px; }
.mw-label { padding: 6px 16px 4px; font-size: 12px; color: var(--mw-muted); letter-spacing: .02em; }
#mw-list { list-style: none; margin: 0; padding: 0 8px; overflow-y: auto; flex: 1; }
#mw-list li { display: flex; align-items: center; gap: 4px; padding: 7px 8px; border-radius: 8px; cursor: pointer; font-size: 14px; color: var(--mw-text); }
#mw-list li:hover { background: var(--mw-hover); }
#mw-list li.mw-cur { background: var(--mw-sel); }
#mw-list li .mw-t { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
#mw-list li .mw-act { display: none; gap: 2px; }
#mw-list li:hover .mw-act, #mw-list li.mw-cur .mw-act { display: inline-flex; }
#mw-list li .mw-act button { border: 0; background: transparent; color: var(--mw-muted); border-radius: 6px; padding: 3px; cursor: pointer; line-height: 0; }
#mw-list li .mw-act button:hover { background: var(--mw-line); color: var(--mw-text); }
#mw-list li .mw-act button.mw-sure { color: #b91c1c; font-size: 12px; line-height: 1.2; padding: 3px 6px; }
.mw-rename { flex: 1; min-width: 0; border: 1px solid var(--mw-accent); border-radius: 6px; background: var(--mw-bg); color: var(--mw-text); font: inherit; font-size: 14px; padding: 2px 6px; outline: none; }
:root[data-mw-theme="dark"] .shiny-chat-btn-attach:hover, :root[data-mw-theme="dark"] .shiny-chat-btn-attach:focus-visible { background: var(--mw-hover) !important; color: var(--mw-text) !important; }
.mw-empty { padding: 10px 16px; font-size: 13px; color: var(--mw-muted); }
.mw-side-foot { border-top: 1px solid var(--mw-line); padding: 8px 10px; display: flex; align-items: center; justify-content: space-between; gap: 8px; font-size: 12px; color: var(--mw-muted); }
/* centre: conversation */
.mw-main { display: flex; flex-direction: column; min-width: 0; min-height: 0; height: 100vh; }
.mw-head { display: flex; align-items: center; gap: 6px; height: 50px; padding: 0 10px; flex: none; }
.mw-head h1 { flex: 1; min-width: 0; margin: 0; font-size: 15px; font-weight: 600; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; text-align: center; }
.mw-sub { text-align: center; color: var(--mw-muted); font-size: 12.5px; padding: 0 16px 4px; flex: none; }
.mw-chatwrap { flex: 1; min-height: 0; width: 100%; max-width: 880px; margin: 0 auto; padding: 0 12px 8px; box-sizing: border-box; }
.mw-chatwrap > shiny-chat-container, .mw-chatwrap > .shiny-chat-container { height: 100% !important; max-height: 100% !important; min-height: 0; }
html, body { overflow: hidden; }
/* right: preview */
#mw-preview { background: var(--mw-bg); border-left: 1px solid var(--mw-line); display: flex; flex-direction: column; min-width: 0; overflow: hidden; }
.mw-prev-in { min-width: 340px; height: 100%; display: flex; flex-direction: column; }
.mw-prev-head { display: flex; align-items: center; gap: 6px; padding: 10px 12px; border-bottom: 1px solid var(--mw-line); flex: none; }
.mw-prev-head .mw-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; font-weight: 600; font-size: 14px; }
.mw-prev-head .mw-kind { color: var(--mw-muted); font-size: 12px; text-transform: uppercase; }
.mw-prev-head a.mw-btn { text-decoration: none; background: var(--mw-accent); color: #fff; padding: 6px 12px; }
.mw-prev-head a.mw-btn:hover { filter: brightness(1.08); }
#mw-prev-body { flex: 1; min-height: 0; overflow: auto; display: flex; align-items: center; justify-content: center; padding: 18px; background: var(--mw-panel); }
#mw-prev-body img { max-width: 100%; max-height: 100%; object-fit: contain; border-radius: 6px; box-shadow: 0 2px 14px rgba(0,0,0,.18); background: #fff; }
#mw-prev-body iframe { width: 100%; height: 100%; border: 0; background: #fff; border-radius: 6px; }
.mw-card { text-align: center; color: var(--mw-text); max-width: 320px; }
.mw-card .mw-ext { display: inline-flex; align-items: center; justify-content: center; width: 84px; height: 104px; border-radius: 10px; background: var(--mw-bg); border: 1px solid var(--mw-line); font-weight: 700; font-size: 20px; color: var(--mw-accent); margin-bottom: 14px; }
.mw-card p { margin: 6px 0; font-size: 13px; color: var(--mw-muted); }
#mw-prev-list { display: flex; gap: 8px; padding: 8px 12px; overflow-x: auto; border-top: 1px solid var(--mw-line); flex: none; }
#mw-prev-list button { flex: none; max-width: 170px; border: 1px solid var(--mw-line); background: var(--mw-bg); color: var(--mw-text); border-radius: 8px; padding: 5px 9px; font-size: 12px; cursor: pointer; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
#mw-prev-list button.mw-on { border-color: var(--mw-accent); color: var(--mw-accent); }
/* the chat component follows the theme */
.mw-chatwrap shiny-chat-container, .mw-chatwrap .shiny-chat-container { background: transparent; }
:root[data-mw-theme="dark"] .shiny-chat-input, :root[data-mw-theme="dark"] .shiny-chat-composer { background: var(--mw-panel) !important; color: var(--mw-text); }
:root[data-mw-theme="dark"] shiny-chat-message { color: var(--mw-text); }
.mw-chatwrap shiny-chat-input, .mw-chatwrap shiny-chat-container { background: transparent !important; }
.mw-shell.mw-prev-open .shiny-chat-message-body img { max-height: 300px; object-fit: contain; }
/* small screens: the two side panes slide over the conversation */
@media (max-width: 900px) {
  .mw-shell { grid-template-columns: minmax(0, 1fr) !important; }
  #mw-side, #mw-preview { position: fixed; top: 0; bottom: 0; z-index: 60; width: min(320px, 88vw); box-shadow: 0 0 30px rgba(0,0,0,.25); transition: transform .22s ease; }
  #mw-side { left: 0; } #mw-preview { right: 0; width: min(520px, 94vw); }
  .mw-shell.mw-no-left #mw-side { transform: translateX(-105%); }
  .mw-shell:not(.mw-prev-open) #mw-preview { transform: translateX(105%); }
  .mw-shell.mw-expanded .mw-main { visibility: visible; }
  #mw-side .mw-side-in, #mw-preview .mw-prev-in { width: 100%; min-width: 0; }
  #mw-preview, #mw-side { grid-column: auto; }
}"""
THEME_BOOT = r"""(function () { try { var t = localStorage.getItem("mw_theme"); if (!t) t = (window.matchMedia && matchMedia("(prefers-color-scheme: dark)").matches) ? "dark" : "light";
  document.documentElement.setAttribute("data-mw-theme", t); document.documentElement.setAttribute("data-bs-theme", t); } catch (e) {} })();"""
LAYOUT_JS = r"""(function () {
  var KEY = "mw_convs_v1", convs = [], CUR = null, shown = null;
  var $ = function (id) { return document.getElementById(id); };
  var ICON_EDIT = '<svg class="mw-icon" viewBox="0 0 24 24"><path d="M4 20h4l10-10-4-4L4 16v4z"/><path d="M13.5 6.5l4 4"/></svg>', ICON_TRASH = '<svg class="mw-icon" viewBox="0 0 24 24"><path d="M5 7h14M10 7V4h4v3M7 7l1 13h8l1-13"/></svg>';
  function load() { try { convs = JSON.parse(localStorage.getItem(KEY) || "[]"); } catch (e) { convs = []; } }
  function save() { var keep = convs.slice(0, 200); for (var n = 0; n < 40; n++) { try { localStorage.setItem(KEY, JSON.stringify(keep)); convs = keep.concat(convs.slice(200)).slice(0, keep.length); return; } catch (e) { if (keep.length < 2) return; keep = keep.slice(0, Math.max(1, Math.floor(keep.length * 0.8))); convs = keep; } } }
  var BUSY = false;
  function note(t) { var h = $("mw-title"), old = h.textContent; h.textContent = t; setTimeout(function () { head(); }, 1800); }
  function send(k, v) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(k, v, { priority: "event" }); }
  function cur() { for (var i = 0; i < convs.length; i++) if (convs[i].id === CUR) return convs[i]; return null; }
  function filesOf(c) { var o = []; if (c) c.turns.forEach(function (t) { (t.files || []).forEach(function (f) { o.push(f); }); }); return o; }
  function small() { return window.matchMedia && matchMedia("(max-width: 900px)").matches; }
  function flag(cls, on) { $("mw-shell").classList.toggle(cls, on); }

  /* ---- chats ---- */
  function renderList() {
    var q = ($("mw-search").value || "").toLowerCase(), ul = $("mw-list"); ul.innerHTML = "";
    var rows = convs.filter(function (c) { return !q || c.title.toLowerCase().indexOf(q) >= 0 || c.turns.some(function (t) { return t.q.toLowerCase().indexOf(q) >= 0 || (t.r || "").toLowerCase().indexOf(q) >= 0; }); });
    if (!rows.length) { ul.innerHTML = '<div class="mw-empty">' + (q ? "No chat matches." : "Your chats will appear here.") + "</div>"; return; }
    rows.forEach(function (c) {
      var li = document.createElement("li"); if (c.id === CUR) li.className = "mw-cur";
      var t = document.createElement("span"); t.className = "mw-t"; t.textContent = c.title; li.appendChild(t);
      var a = document.createElement("span"); a.className = "mw-act";
      var b1 = document.createElement("button"); b1.title = "Rename"; b1.innerHTML = ICON_EDIT;
      b1.onclick = function (e) {
        e.stopPropagation(); var inp = document.createElement("input"); inp.className = "mw-rename"; inp.value = c.title; inp.maxLength = 80; li.replaceChild(inp, t); a.style.display = "none"; inp.focus(); inp.select();
        var done = false; function fin(ok) { if (done) return; done = true; if (ok && inp.value.trim()) { c.title = inp.value.trim(); save(); } renderList(); head(); }
        inp.onclick = function (ev) { ev.stopPropagation(); }; inp.onblur = function () { fin(true); };
        inp.onkeydown = function (ev) { if (ev.key === "Enter") fin(true); else if (ev.key === "Escape") fin(false); };
      };
      var b2 = document.createElement("button"); b2.title = "Delete"; b2.innerHTML = ICON_TRASH;
      b2.onclick = function (e) {
        e.stopPropagation();
        if (!b2.dataset.sure) { b2.dataset.sure = "1"; b2.textContent = "Delete?"; b2.className = "mw-sure"; setTimeout(function () { if (b2.isConnected) { delete b2.dataset.sure; b2.className = ""; b2.innerHTML = ICON_TRASH; } }, 3000); return; }
        convs = convs.filter(function (x) { return x.id !== c.id; }); save(); if (CUR === c.id) newChat(true); else renderList();
      };
      a.appendChild(b1); a.appendChild(b2); li.appendChild(a);
      li.onclick = function () { openChat(c.id); }; ul.appendChild(li);
    });
  }
  function head() { var c = cur(); $("mw-title").textContent = c ? c.title : "New chat"; }
  function newChat(force) { if (BUSY && force !== true) { note("Wait for the answer to finish"); return; } CUR = null; send("mw_cmd", { cmd: "new", ts: Date.now() }); head(); renderList(); panelFor(null); if (small()) flag("mw-no-left", true); }
  function openChat(id) {
    if (BUSY) { note("Wait for the answer to finish"); return; }
    var c = null; for (var i = 0; i < convs.length; i++) if (convs[i].id === id) c = convs[i]; if (!c) return;
    CUR = id; send("mw_cmd", { cmd: "open", ts: Date.now(), turns: c.turns.map(function (t) { return { q: t.q, r: t.r || "", a: t.a || t.r || "" }; }) });
    head(); renderList(); panelFor(c); if (small()) flag("mw-no-left", true);
  }
  function onTurn(m) {
    var c = cur();
    if (!c) { c = { id: "c" + Date.now(), title: (m.q || "Image").replace(/\s+/g, " ").slice(0, 60), ts: Date.now(), turns: [] }; convs.unshift(c); CUR = c.id; }
    c.turns.push({ q: m.q, r: m.r, a: m.a, files: m.files || [] });
    var i = convs.indexOf(c); if (i > 0) { convs.splice(i, 1); convs.unshift(c); }
    save(); head(); renderList(); panelFor(c, true);
  }

  /* ---- preview ---- */
  function kindOf(f) { var e = (f.name.split(".").pop() || "").toLowerCase(); return e; }
  function showFile(f) {
    if (!f) return; shown = f; var k = kindOf(f), body = $("mw-prev-body"); body.innerHTML = "";
    $("mw-prev-name").textContent = f.name; $("mw-prev-kind").textContent = k; var dl = $("mw-dl"); dl.href = f.url; dl.setAttribute("download", f.name);
    if (["png", "jpg", "jpeg", "gif", "webp", "svg"].indexOf(k) >= 0) { var im = document.createElement("img"); im.src = f.url; im.alt = f.name; body.appendChild(im); }
    else if (k === "pdf") { var fr = document.createElement("iframe"); fr.src = f.url; body.appendChild(fr); }
    else { var d = document.createElement("div"); d.className = "mw-card"; d.innerHTML = '<div class="mw-ext"></div><div><b></b></div><p>The browser cannot show this file here. Download it and open it in its own application.</p>'; d.querySelector(".mw-ext").textContent = k.toUpperCase(); d.querySelector("b").textContent = f.name; body.appendChild(d); }
    flag("mw-prev-open", true); thumbs();
  }
  function thumbs() {
    var box = $("mw-prev-list"), fs = filesOf(cur()); box.innerHTML = ""; box.style.display = fs.length > 1 ? "flex" : "none";
    fs.forEach(function (f) { var b = document.createElement("button"); b.textContent = f.name; b.title = f.name; if (shown && shown.url === f.url) b.className = "mw-on"; b.onclick = function () { showFile(f); }; box.appendChild(b); });
  }
  function panelFor(c, open) {
    var fs = filesOf(c); shown = null;
    if (!fs.length) { flag("mw-prev-open", false); flag("mw-expanded", false); $("mw-prev-body").innerHTML = ""; thumbs(); return; }
    if (open) showFile(fs[fs.length - 1]); else { $("mw-prev-body").innerHTML = ""; flag("mw-prev-open", false); thumbs(); }
  }

  /* ---- wiring ---- */
  function init() {
    if (!$("mw-shell") || $("mw-shell").dataset.ready) return; $("mw-shell").dataset.ready = "1";
    load(); renderList(); head(); thumbs();
    try { if (small() || localStorage.getItem("mw_left") === "0") flag("mw-no-left", true); } catch (e) {}
    if (window.matchMedia) { var mq = matchMedia("(max-width: 900px)"); var onmq = function (e) { if (e.matches) flag("mw-no-left", true); }; if (mq.addEventListener) mq.addEventListener("change", onmq); }
    $("mw-new").onclick = function () { newChat(); };
    $("mw-search").oninput = renderList;
    $("mw-hide-left").onclick = function () { flag("mw-no-left", true); try { localStorage.setItem("mw_left", "0"); } catch (e) {} };
    $("mw-show-left").onclick = function () { var off = $("mw-shell").classList.contains("mw-no-left"); flag("mw-no-left", !off); try { localStorage.setItem("mw_left", off ? "1" : "0"); } catch (e) {} };
    $("mw-show-prev").onclick = function () { var c = cur(), fs = filesOf(c); if (fs.length) { if (!shown) showFile(fs[fs.length - 1]); else flag("mw-prev-open", !$("mw-shell").classList.contains("mw-prev-open")); } else flag("mw-prev-open", !$("mw-shell").classList.contains("mw-prev-open")); };
    $("mw-close").onclick = function () { flag("mw-prev-open", false); flag("mw-expanded", false); };
    $("mw-expand").onclick = function () { flag("mw-expanded", !$("mw-shell").classList.contains("mw-expanded")); };
    $("mw-theme").onclick = function () { var t = document.documentElement.getAttribute("data-mw-theme") === "dark" ? "light" : "dark"; document.documentElement.setAttribute("data-mw-theme", t); document.documentElement.setAttribute("data-bs-theme", t); try { localStorage.setItem("mw_theme", t); } catch (e) {} };
    document.addEventListener("click", function (ev) {   /* a picture in the conversation opens in the preview */
      var im = ev.target && ev.target.closest ? ev.target.closest(".shiny-chat-message-body img, shiny-chat-message img, .message-content img") : null;
      if (im && !im.closest("#mw-preview")) { var u = im.getAttribute("src") || ""; showFile({ name: (im.alt && im.alt.length < 60 ? im.alt : "image") + (/\.(png|jpe?g|gif|webp|svg)(\?|$)/i.test(u) ? "" : ".png"), url: u }); }
    });
  }
  document.addEventListener("DOMContentLoaded", init); init(); setTimeout(init, 400);
  /* Shiny fires its events through jQuery (not as DOM events): wait for the Shiny object instead, then for the connection */
  var wired = false, told = false;
  function wire() {
    init();
    if (!wired && window.Shiny && Shiny.addCustomMessageHandler) {
      wired = true;
      Shiny.addCustomMessageHandler("mw_turn", onTurn);
      Shiny.addCustomMessageHandler("mw_busy", function (m) { BUSY = !!m.on; });
      Shiny.addCustomMessageHandler("mw_mode", function (m) { $("mw-mode").textContent = m.jobs ? "This browser only" : "This browser only · jobs off"; });
    }
    if (wired && !told && Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected()) { told = true; send("mw_ready", Date.now()); }
    return wired && told;
  }
  var tick = setInterval(function () { if (wire()) clearInterval(tick); }, 150);
})();"""
SHELL_TOP = r"""<div class="mw-shell" id="mw-shell">
  <aside id="mw-side"><div class="mw-side-in">
    <div class="mw-brand"><span>Mwanza assist</span><button class="mw-btn" id="mw-hide-left" title="Hide the chats" aria-label="Hide the chats"><svg class="mw-icon" viewBox="0 0 24 24"><rect x="3.5" y="4.5" width="17" height="15" rx="2.5"/><path d="M9.5 4.5v15"/></svg></button></div>
    <button class="mw-btn mw-new" id="mw-new"><svg class="mw-icon" viewBox="0 0 24 24"><path d="M12 5v14M5 12h14"/></svg> New chat</button>
    <div class="mw-search"><svg class="mw-icon" viewBox="0 0 24 24"><circle cx="11" cy="11" r="6.5"/><path d="M20 20l-4-4"/></svg><input id="mw-search" type="search" placeholder="Search chats" autocomplete="off"></div>
    <div class="mw-label">Recents</div>
    <ul id="mw-list"></ul>
    <div class="mw-side-foot"><span id="mw-mode" title="Your chats are kept in this browser only, on this computer">This browser only</span><button class="mw-btn" id="mw-theme" title="Light / dark" aria-label="Light or dark theme"><svg class="mw-icon" viewBox="0 0 24 24"><circle cx="12" cy="12" r="4"/><path d="M12 3v2M12 19v2M3 12h2M19 12h2M5.6 5.6l1.4 1.4M17 17l1.4 1.4M5.6 18.4L7 17M17 7l1.4-1.4"/></svg></button></div>
  </div></aside>
  <main class="mw-main">
    <div class="mw-head">
      <button class="mw-btn" id="mw-show-left" title="Show the chats" aria-label="Show the chats"><svg class="mw-icon" viewBox="0 0 24 24"><path d="M4 7h16M4 12h16M4 17h10"/></svg></button>
      <h1 id="mw-title">New chat</h1>
      <button class="mw-btn" id="mw-show-prev" title="Show the preview" aria-label="Show the preview"><svg class="mw-icon" viewBox="0 0 24 24"><rect x="3.5" y="4.5" width="17" height="15" rx="2.5"/><path d="M14.5 4.5v15"/></svg></button>
    </div>
    <div class="mw-sub">Every figure comes from the catalogue engine, with its unit, period and warnings.</div>
    <div class="mw-chatwrap">"""
SHELL_BOTTOM = r"""    </div>
  </main>
  <aside id="mw-preview"><div class="mw-prev-in">
    <div class="mw-prev-head">
      <span class="mw-name" id="mw-prev-name">Preview</span><span class="mw-kind" id="mw-prev-kind"></span>
      <a class="mw-btn" id="mw-dl" href="#" download>Download</a>
      <button class="mw-btn" id="mw-expand" title="Expand" aria-label="Expand"><svg class="mw-icon" viewBox="0 0 24 24"><path d="M14 4h6v6M10 20H4v-6M20 4l-7 7M4 20l7-7"/></svg></button>
      <button class="mw-btn" id="mw-close" title="Close the preview" aria-label="Close the preview"><svg class="mw-icon" viewBox="0 0 24 24"><path d="M6 6l12 12M18 6L6 18"/></svg></button>
    </div>
    <div id="mw-prev-body"></div>
    <div id="mw-prev-list"></div>
  </div></aside>
</div>"""

ATTACH_HTML = """
<div class="att-row" id="att-row">
  <button type="button" class="att-pill" id="att-btn" title="Attach an image: a screenshot of a request, a table or a chart">
    <svg viewBox="0 0 24 24"><path d="M21.4 11.1l-9.2 9.2a5.5 5.5 0 0 1-7.8-7.8l9.2-9.2a3.7 3.7 0 0 1 5.2 5.2l-9.2 9.2a1.8 1.8 0 0 1-2.6-2.6l8.5-8.5"/></svg>Attach image</button>
  <span class="att-hint" id="att-hint">or paste (Ctrl+V) or drop a screenshot</span>
  <span class="att-chip" id="att-chip" hidden><img id="att-thumb" alt=""><span class="att-name" id="att-name"></span><span class="att-ready">sent with your next question</span><button type="button" id="att-x" aria-label="Remove the image">×</button></span>
  <input type="file" id="att-file" accept="image/*" hidden>
</div>
"""

ATTACH_JS = """
(function () {
  var $ = function (id) { return document.getElementById(id); };
  function send(v) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("img_data", v, { priority: "event" }); }
  function clear() { if ($("att-chip")) { $("att-chip").hidden = true; $("att-hint").hidden = false; $("att-thumb").removeAttribute("src"); $("att-file").value = ""; } send(null); }
  function take(file) {
    if (!file || !/^image\\//.test(file.type)) return;
    var r = new FileReader();
    r.onload = function () {
      var im = new Image();
      im.onload = function () {
        var k = Math.min(1, 1568 / Math.max(im.width, im.height)), c = document.createElement("canvas");
        c.width = Math.max(1, Math.round(im.width * k)); c.height = Math.max(1, Math.round(im.height * k));
        var g = c.getContext("2d"); g.fillStyle = "#fff"; g.fillRect(0, 0, c.width, c.height); g.drawImage(im, 0, 0, c.width, c.height);
        var url = c.toDataURL("image/jpeg", 0.88), name = file.name || "pasted image";
        $("att-thumb").src = url; $("att-name").textContent = name; $("att-chip").hidden = false; $("att-hint").hidden = true;
        send({ name: name, media_type: "image/jpeg", data: url.split(",")[1], ts: Date.now() });
      };
      im.src = r.result;
    };
    r.readAsDataURL(file);
  }
  function init() {
    if (!$("att-btn") || $("att-btn").dataset.ready) return; $("att-btn").dataset.ready = "1";
    $("att-btn").addEventListener("click", function () { $("att-file").click(); });
    $("att-file").addEventListener("change", function () { take(this.files[0]); });
    $("att-x").addEventListener("click", clear);
  }
  document.addEventListener("DOMContentLoaded", init); init(); setTimeout(init, 500);
  document.addEventListener("paste", function (e) { var it = (e.clipboardData || {}).items || []; for (var i = 0; i < it.length; i++) if (it[i].type.indexOf("image/") === 0) { take(it[i].getAsFile()); e.preventDefault(); break; } });
  ["dragenter", "dragover"].forEach(function (n) { window.addEventListener(n, function (e) { if (e.dataTransfer && Array.prototype.indexOf.call(e.dataTransfer.types || [], "Files") >= 0) { e.preventDefault(); document.body.classList.add("att-drop"); } }); });
  ["dragleave", "drop"].forEach(function (n) { window.addEventListener(n, function (e) { document.body.classList.remove("att-drop"); if (n === "drop" && e.dataTransfer && e.dataTransfer.files.length) { e.preventDefault(); take(e.dataTransfer.files[0]); } }); });
  var reg = setInterval(function () { if (window.Shiny && Shiny.addCustomMessageHandler) { Shiny.addCustomMessageHandler("att_clear", clear); clearInterval(reg); } }, 200);   /* Shiny events are jQuery events, not DOM events: wait for the object */
})();
"""

app_ui = ui.page_fillable(
    ui.head_content(ui.tags.script(THEME_BOOT)),
    ui.tags.style(CSS),
    ui.tags.style(LAYOUT_CSS),
    ui.HTML(SHELL_TOP),
    *([] if NATIVE_ATTACH else [ui.HTML(ATTACH_HTML), ui.tags.script(ATTACH_JS)]),
    ui.chat_ui("chat", allow_attachments=IMAGE_TYPES) if NATIVE_ATTACH else ui.chat_ui("chat"),
    ui.HTML(SHELL_BOTTOM),
    ui.tags.script(LAYOUT_JS),
    title="Mwanza assist",
    padding=0, gap=0,
)


def trim(hist, keep=20):
    """Keep the last messages, starting at a question typed by the user: a tool result must never lose the tool call before it (the API refuses it)."""
    cut = max(0, len(hist) - keep)
    while cut < len(hist) and not (hist[cut].get("role") == "user" and isinstance(hist[cut].get("content"), str)):
        cut += 1
    return hist[cut:]


def from_this_computer(session):
    """True when the page was opened from the computer that runs it (pipeline jobs start only there). SIA_CHAT_JOBS: local (default) | all | none."""
    mode = os.environ.get("SIA_CHAT_JOBS", "local").strip().lower()
    if mode in ("all", "none"):
        return mode == "all"
    try:
        conn = session.http_conn
        host = conn.client.host if conn.client else ""
        if conn.headers.get("x-forwarded-for") or conn.headers.get("forwarded"):
            return False
        return host in ("127.0.0.1", "::1", "localhost")
    except Exception:
        return False


def server(input, output, session):
    jobs_ok = from_this_computer(session)
    hello = "Hello, I'm Mwanza assist. Which figure do you need? For example: *What share of LQAS lots passed in 2026, by block?*"
    if not jobs_ok:
        hello += "\n\n*Pipeline jobs (refresh, weekly deck, push) are off on this page because it was opened from another computer; figures, maps and analyses work as usual.*"
    try:  # shinychat 0.7 and later: a greeting; the conversation is kept by this page, not by the chat component
        chat = ui.Chat(id="chat", greeting=hello, history=False)
    except TypeError:  # older shiny: startup messages
        chat = ui.Chat(id="chat", messages=[hello])
    state = {"bot": None, "history": [], "img_used": None, "epoch": 0}

    def bot():
        if state["bot"] is None:
            try:
                state["bot"] = Assistant(allow_jobs=jobs_ok)
            except TypeError:  # an older assistant_core without the switch: jobs stay available only from this computer
                state["bot"] = Assistant()
        return state["bot"]

    @reactive.effect
    @reactive.event(input.mw_ready)
    async def _ready():
        await session.send_custom_message("mw_mode", {"jobs": bool(jobs_ok)})

    @reactive.effect
    @reactive.event(input.mw_cmd)
    async def _cmd():
        """New chat / open an earlier chat: the conversation shown and the history of the model are rebuilt from what the browser kept."""
        c = input.mw_cmd() or {}
        state["epoch"] += 1
        state["history"] = []
        await chat.clear_messages(greeting=False)
        if c.get("cmd") == "new":
            await chat.append_message(hello)
            return
        turns = [t for t in (c.get("turns") or []) if isinstance(t, dict)][-MAX_TURNS:]
        for t in turns:
            q, r, a = (str(t.get(k) or "")[:MAX_TEXT] for k in ("q", "r", "a"))
            if q:
                await chat.append_message({"role": "user", "content": q})
            if r:
                await chat.append_message({"role": "assistant", "content": r})
            if q and (a or r):
                state["history"] += [{"role": "user", "content": q}, {"role": "assistant", "content": a or r}]
        state["history"] = trim(state["history"])

    @chat.on_user_submit
    async def _():
        ui_in = chat.user_input()
        question = getattr(ui_in, "text", ui_in)  # newer shinychat returns (text, attachments), older ones the text
        attach = None
        if NATIVE_ATTACH:
            attach = attachments_from(ui_in)
            if attach is None:
                await chat.append_message("An attached image is too large (over 4 MB). Attach a smaller screenshot.")
                return
            attach = attach or None
        elif input.img_data.is_set() and input.img_data():            # sent by the page (reduced to 1568 px); used once, then the chip is cleared
            up = input.img_data()
            if up.get("ts") != state["img_used"]:
                state["img_used"] = up.get("ts")
                if len(up.get("data", "")) > 6_000_000:
                    await chat.append_message("That image is too large (over 4 MB). Attach a smaller screenshot.")
                    return
                attach = [(up.get("media_type", "image/jpeg"), up["data"])]
                await session.send_custom_message("att_clear", {})
        epoch = state["epoch"]
        await session.send_custom_message("mw_busy", {"on": True})
        try:
            try:
                reply, hist, calls = await asyncio.to_thread(bot().ask, question, state["history"], attach)
            except SystemExit as e:
                await chat.append_message(str(e))
                return
            except Exception as e:
                await chat.append_message("The assistant could not answer: %s" % str(e)[:200])
                return
            if epoch != state["epoch"]:   # another chat was opened meanwhile: this answer belongs to the earlier one
                return
            state["history"] = trim(hist)  # keep the conversation short
            t = trail(calls)
            imgs, seen, made = "", set(), []
            for path, fname in getattr(bot(), "files", []):   # files made for this question (maps, decks, charts): shown when images, always offered as downloads
                if fname in seen or not os.path.exists(path):
                    continue
                seen.add(fname)
                name = "%s_%s" % (uuid.uuid4().hex[:6], fname)
                shutil.copyfile(path, os.path.join(CHARTS, name))
                url = "charts/" + quote(name)
                made.append({"name": fname, "url": url})
                if fname.lower().endswith(".png"):
                    imgs += "\n\n![%s](%s)" % (fname, url)
                imgs += "\n\n[Download %s](%s)" % (fname, url)
            for b in getattr(bot(), "images", []):
                name = "c_%s.png" % uuid.uuid4().hex[:10]
                with open(os.path.join(CHARTS, name), "wb") as f:
                    f.write(b)
                made.append({"name": "chart.png", "url": "charts/" + name})
                imgs += "\n\n![chart](charts/%s)\n\n[Download this image](charts/%s)" % (name, name)
            shown = reply + imgs + ("\n\n<details><summary>Data used</summary>\n\n" + "\n".join("- `%s`" % x for x in t) + "\n\n</details>" if t else "")
            await chat.append_message(shown)
            await session.send_custom_message("mw_turn", {"q": (question or "").strip() or "(image)", "r": shown, "a": reply, "files": made})
        finally:
            await session.send_custom_message("mw_busy", {"on": False})


app = App(app_ui, server, static_assets={"/charts": CHARTS})
