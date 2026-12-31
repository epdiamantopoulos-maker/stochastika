"""Μαθηματικοί τύποι για τη ροή πλήρους κειμένου (en/r-feed.xml, R-bloggers).

Το Quarto βάζει στις ροές κάθε τύπο ως εικόνα από το latex.codecogs.com, που
πλέον προσθέτει διαφήμιση δίπλα στον τύπο. Εδώ οι τύποι γίνονται:
  - απλό HTML, όσοι γράφονται με πλάγια, δείκτες και εκθέτες (οι περισσότεροι),
  - εικόνες PNG στο δικό μας site, οι υπόλοιποι (κλάσματα, ρίζες κ.λπ.).
Χρησιμοποιεί μόνο το pandoc και το typst που περιέχει το Quarto.

Εικόνες φτιάχνονται για όλα τα δημοσιευμένα αγγλικά άρθρα και όχι μόνο για τα
10 της ροής: το R-bloggers συνεχίζει να τις ζητά και αφού το άρθρο βγει από τη ροή.
"""
import hashlib
import html
import json
import re
import struct
import subprocess
import tempfile
from pathlib import Path
from urllib.parse import unquote

DIR = "en/r-feed-math"
IMG = re.compile(r'<img src="https://latex\.codecogs\.com/png\.latex\?([^"]*)"[^>]*>')
HEAD = '#set page(width: auto, height: auto, margin: (x: 1pt, y: 2pt), fill: white)\n#set text(size: 12pt)\n'


def norm(tex):
    return re.sub(r"\s+", " ", tex).strip()


def quarto(args, **kw):
    return subprocess.run(["quarto", *args], capture_output=True, text=True, encoding="utf-8", **kw)


def for_typst(tex):
    """Παρακάμπτει σημεία όπου το pandoc γράφει λάθος κώδικα typst."""
    # οι παρενθέσεις μεγαλώνουν μόνες τους
    tex = re.sub(r"\\[bB]ig[lrm]?(?![A-Za-z])", "", tex).replace(r"\begin{aligned}[t]", r"\begin{aligned}")
    # κόμμα μέσα σε {…} ή σε cases/πίνακα, έξω από παρενθέσεις: θα διαβαζόταν ως διαχωριστής
    out, stack = [], []
    for tok in re.findall(r"\\begin\{\w+\}|\\end\{\w+\}|\\[A-Za-z]+|\\.|.", tex, re.S):
        if tok.startswith(r"\begin"):
            stack.append("env" if "aligned" not in tok else "(")
        elif tok in "{(":
            stack.append(tok)
        elif (tok in "})" or tok.startswith(r"\end")) and stack:
            stack.pop()
        out.append(r"\text{,}" if tok == "," and stack and stack[-1] != "(" else tok)
    return "".join(out)


def pandoc(texs, to, display=()):
    """Μετατρέπει κάθε τύπο χωριστά· επιστρέφει λίστα με το ίδιο μήκος."""
    mark = "FEEDMATHSEP"
    blocks = []
    for t in texs:
        if to == "typst":
            t_out = for_typst(t)
        else:
            t_out = t
        kind = "DisplayMath" if t in display else "InlineMath"
        blocks.append({"t": "Para", "c": [{"t": "Math", "c": [{"t": kind}, t_out]}]})
        blocks.append({"t": "Para", "c": [{"t": "Str", "c": mark}]})
    doc = {"pandoc-api-version": [1, 23, 1], "meta": {}, "blocks": blocks}
    r = quarto(["pandoc", "-f", "json", "-t", to, "--wrap=none"], input=json.dumps(doc))
    if r.returncode:
        raise RuntimeError(r.stderr[-500:])
    parts = r.stdout.split(f"<p>{mark}</p>" if to == "html" else mark)
    return [p.strip() for p in parts[: len(texs)]]


def as_html(texs):
    out = {}
    for t, h in zip(texs, pandoc(texs, "html")):
        m = re.fullmatch(r'<p><span class="math \w+">(.*)</span></p>', h, re.S)
        if m and "\\" not in m[1] and "$" not in m[1]:
            out[t] = m[1]
    return out


def name(tex):
    return hashlib.sha1(tex.encode()).hexdigest()[:14] + ".png"


def compile_png(items, folder):
    """items: [(tex, κώδικας typst)]. Αν κάποιος τύπος δεν περνά, τον απομονώνει."""
    if not items:
        return
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp, "m.typ")
        src.write_text(HEAD + "\n#pagebreak()\n".join(c for _, c in items), encoding="utf-8")
        r = quarto(["typst", "compile", "--ppi", "192", str(src), str(Path(tmp, "{n}.png"))])
        pages = {int(p.stem): p for p in Path(tmp).glob("*.png")}
        if r.returncode == 0 and len(pages) == len(items):
            for i, (tex, _) in enumerate(items, 1):
                (folder / name(tex)).write_bytes(pages[i].read_bytes())
            return
    if len(items) == 1:
        print(f"feed_math: δεν έγινε εικόνα ο τύπος {items[0][0]}")
        return
    half = len(items) // 2
    compile_png(items[:half], folder)
    compile_png(items[half:], folder)


def replace_math(text, out, site):
    feed = [norm(html.unescape(unquote(m))) for m in IMG.findall(text)]
    if not feed:
        return text
    texs, display = dict.fromkeys(feed), set()
    for f in out.glob("en/posts/*/index.html"):
        for kind, m in re.findall(r'<span class="math (inline|display)">(.*?)</span>', f.read_text(encoding="utf-8"), re.S):
            t = norm(html.unescape(m).strip()[2:-2])
            texs[t] = None
            if kind == "display":
                display.add(t)
    texs = list(texs)
    simple = as_html(texs)
    rest = [t for t in texs if t not in simple]
    folder = out / DIR
    folder.mkdir(parents=True, exist_ok=True)
    todo = [t for t in rest if not (folder / name(t)).exists()]
    if todo:
        # σε γραμμή κειμένου: μικρό στιλ, αλλά ως block, αλλιώς η σελίδα κόβει τα κλάσματα
        typ = [re.sub(r"([\w.]+)\^\(‾\)", r"macron(\1)", c) for c in pandoc(todo, "typst", display)]
        code = [c if t in display else f"$ #math.inline({c}.body) $" for t, c in zip(todo, typ)]
        compile_png(list(zip(todo, code)), folder)

    def sub(m):
        t = norm(html.unescape(unquote(m[1])))
        if t in simple:
            return simple[t]
        png, alt = folder / name(t), html.escape(t)
        if not png.exists():
            return f"<code>{alt}</code>"
        w, h = struct.unpack(">II", png.read_bytes()[16:24])
        return (f'<img src="{site}{DIR}/{png.name}" alt="{alt}" width="{round(w / 2)}" '
                f'height="{round(h / 2)}" style="vertical-align: middle;">')

    new = IMG.sub(sub, text)
    print(f"feed_math: {len(texs)} τύποι, {len(simple)} ως κείμενο, {len(rest)} ως εικόνα")
    return new
