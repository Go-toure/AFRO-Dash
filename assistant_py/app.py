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

CHARTS = tempfile.mkdtemp(prefix="sia_charts_")  # chart images are served as files: the chat component strips data: images

CSS = """
/* every output of the chat (maps, charts, slides previews, tables) is centred and never wider than the message: nothing is cut on the right */
shiny-chat-container, shiny-chat-messages, shiny-chat-message, .chat-message, .message-content { max-width: 100%; min-width: 0; overflow-x: hidden; }
shiny-chat-message img, .message-content img, .markdown img { display: block; margin: 10px auto; max-width: 100% !important; width: auto; height: auto; border-radius: 6px; box-shadow: 0 1px 6px rgba(0,0,0,.25); }
shiny-chat-message p:has(> a[href*="charts/"]), .message-content p:has(> a[href*="charts/"]) { text-align: center; margin: 4px 0 12px; }
shiny-chat-message table, .message-content table { display: block; max-width: 100%; overflow-x: auto; margin: 8px auto; }
shiny-chat-message pre, .message-content pre { max-width: 100%; overflow-x: auto; }
"""

app_ui = ui.page_fillable(
    ui.h4("Mwanza assist"),
    ui.p("Ask about LQAS, administrative coverage, Form A, preparedness, vaccine accountability, social mobilization, team supervision, independent monitoring or the raw forms. "
         "Every figure comes from the catalogue engine and is shown with its unit, period and warnings.", class_="text-muted"),
    ui.tags.style(CSS),
    ui.input_file("img", "Attach an image (used with your next question)", accept=[".png", ".jpg", ".jpeg", ".webp", ".gif"], multiple=False, button_label="Attach image", placeholder="screenshot of a request, table or chart"),
    ui.chat_ui("chat"),
    title="Mwanza assist",
)


def trim(hist, keep=20):
    """Keep the last messages, starting at a question typed by the user: a tool result must never lose the tool call before it (the API refuses it)."""
    cut = max(0, len(hist) - keep)
    while cut < len(hist) and not (hist[cut].get("role") == "user" and isinstance(hist[cut].get("content"), str)):
        cut += 1
    return hist[cut:]


def read_image_file(path):
    """An uploaded image -> (media_type, base64): reduced to 1568 px on the long side (what the model reads) and under the 5 MB limit."""
    import base64, io
    from PIL import Image
    im = Image.open(path); im.load()
    if max(im.size) > 1568:
        k = 1568.0 / max(im.size); im = im.resize((max(1, int(im.width * k)), max(1, int(im.height * k))))
    buf = io.BytesIO()
    if im.mode in ("RGBA", "LA", "P"):
        im.convert("RGBA").save(buf, "PNG"); mt = "image/png"
    else:
        im.convert("RGB").save(buf, "JPEG", quality=88); mt = "image/jpeg"
    return mt, base64.b64encode(buf.getvalue()).decode("ascii")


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
        up = input.img()
        if up and up[0]["datapath"] != state["img_used"]:      # an upload is used once, with the question typed after it
            state["img_used"] = up[0]["datapath"]
            try:
                attach = [read_image_file(up[0]["datapath"])]
            except Exception as e:
                await chat.append_message("I could not read that image (%s). Attach a PNG, JPG, WEBP or GIF." % str(e)[:120])
                return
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
