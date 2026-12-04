"""Internal chat page on the SIA data (Shiny for Python, native tool calling through the catalogue engine).   Author: Gorgui Ba Toure

Run on the owner's computer:   pip install -r requirements.txt   then   set ANTHROPIC_API_KEY=...   (and SIA_CHAT_MODEL=...)   then   shiny run app.py   (agent repository: shiny run chat_app/app.py)
The model answers only through the engine (tools/catalog_engine.py): aggregated figures with unit, period and warnings; it never sees a record and writes no code.
INTERNAL USE: the page has no sign-in; do not publish it publicly. The public AFRO-Dash assistant is a separate decision (workflows/18, section 3d).
"""
import asyncio, os, shutil, sys, tempfile, uuid

from shiny import App, ui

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

CHARTS = tempfile.mkdtemp(prefix="sia_charts_")  # chart images are served as files: the chat component strips data: images

CSS = """
/* every output of the chat (maps, charts, slides previews, tables) is centred and never wider than the message: nothing is cut on the right */
shiny-chat-container, shiny-chat-messages, shiny-chat-message, .chat-message, .message-content { max-width: 100%; min-width: 0; overflow-x: hidden; }
shiny-chat-message img, .message-content img, .markdown img { display: block; margin: 10px auto; max-width: 100% !important; width: auto; height: auto; border-radius: 6px; box-shadow: 0 1px 6px rgba(0,0,0,.25); }
shiny-chat-message p:has(> a[href*="charts/"]), .message-content p:has(> a[href*="charts/"]) { text-align: center; margin: 4px 0 12px; }
shiny-chat-message table, .message-content table { display: block; max-width: 100%; overflow-x: auto; margin: 8px auto; }
shiny-chat-message pre, .message-content pre { max-width: 100%; overflow-x: auto; }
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

ATTACH_HTML = """
<div class="att-row" id="att-row">
  <button type="button" class="att-pill" id="att-btn" title="Attach an image: a screenshot of a request, a table or a chart">
    <svg viewBox="0 0 24 24"><path d="M21.4 11.1l-9.2 9.2a5.5 5.5 0 0 1-7.8-7.8l9.2-9.2a3.7 3.7 0 0 1 5.2 5.2l-9.2 9.2a1.8 1.8 0 0 1-2.6-2.6l8.5-8.5"/></svg>Attach image</button>
  <span class="att-hint" id="att-hint">or paste (Ctrl+V) or drop a screenshot</span>
  <span class="att-chip" id="att-chip" hidden><img id="att-thumb" alt=""><span class="att-name" id="att-name"></span><span class="att-ready">sent with your next question</span><button type="button" id="att-x" aria-label="Remove the image">\u00d7</button></span>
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
  document.addEventListener("shiny:connected", function () { if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler("att_clear", clear); });
})();
"""

app_ui = ui.page_fillable(
    ui.h4("Mwanza assist"),
    ui.p("Ask about LQAS, administrative coverage, Form A, preparedness, vaccine accountability, social mobilization, team supervision, independent monitoring or the raw forms. "
         "Every figure comes from the catalogue engine and is shown with its unit, period and warnings.", class_="text-muted"),
    ui.tags.style(CSS),
    *([] if NATIVE_ATTACH else [ui.HTML(ATTACH_HTML), ui.tags.script(ATTACH_JS)]),
    ui.chat_ui("chat", allow_attachments=IMAGE_TYPES) if NATIVE_ATTACH else ui.chat_ui("chat"),
    title="Mwanza assist",
)


def trim(hist, keep=20):
    """Keep the last messages, starting at a question typed by the user: a tool result must never lose the tool call before it (the API refuses it)."""
    cut = max(0, len(hist) - keep)
    while cut < len(hist) and not (hist[cut].get("role") == "user" and isinstance(hist[cut].get("content"), str)):
        cut += 1
    return hist[cut:]


def server(input, output, session):
    hello = "Hello, I'm Mwanza assist. Which figure do you need? For example: *What share of LQAS lots passed in 2026, by block?*"
    try:  # shinychat 0.7 and later: a greeting; the conversation is kept by this page, not by the chat component
        chat = ui.Chat(id="chat", greeting=hello, history=False)
    except TypeError:  # older shiny: startup messages
        chat = ui.Chat(id="chat", messages=[hello])
    state = {"bot": None, "history": [], "img_used": None}

    def bot():
        if state["bot"] is None:
            state["bot"] = Assistant()
        return state["bot"]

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
        try:
            reply, hist, calls = await asyncio.to_thread(bot().ask, question, state["history"], attach)
        except SystemExit as e:
            await chat.append_message(str(e))
            return
        except Exception as e:
            await chat.append_message("The assistant could not answer: %s" % str(e)[:200])
            return
        state["history"] = trim(hist)  # keep the conversation short
        t = trail(calls)
        imgs, seen = "", set()
        for path, fname in getattr(bot(), "files", []):   # files made for this question (maps, decks, charts): shown when images, always offered as downloads
            if fname in seen or not os.path.exists(path):
                continue
            seen.add(fname)
            name = "%s_%s" % (uuid.uuid4().hex[:6], fname)
            shutil.copyfile(path, os.path.join(CHARTS, name))
            if fname.lower().endswith(".png"):
                imgs += "\n\n![%s](charts/%s)" % (fname, name)
            imgs += "\n\n[Download %s](charts/%s)" % (fname, name)
        for b in getattr(bot(), "images", []):
            name = "c_%s.png" % uuid.uuid4().hex[:10]
            with open(os.path.join(CHARTS, name), "wb") as f:
                f.write(b)
            imgs += "\n\n![chart](charts/%s)\n\n[Download this image](charts/%s)" % (name, name)
        await chat.append_message(reply + imgs + ("\n\n<details><summary>Data used</summary>\n\n" + "\n".join("- `%s`" % x for x in t) + "\n\n</details>" if t else ""))


app = App(app_ui, server, static_assets={"/charts": CHARTS})
