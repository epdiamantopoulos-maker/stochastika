"""Μετατρέπει τους σχετικούς συνδέσμους των ροών RSS σε απόλυτους.

Το Quarto γράφει στο πλήρες κείμενο της ροής (π.χ. en/r-feed.xml για το
R-bloggers) συνδέσμους όπως "../../../en/posts/x/index.html", σχετικούς με
τη σελίδα του άρθρου. Οι συλλέκτες RSS τους διαβάζουν σχετικά με τη ροή και
καταλήγουν σε λάθος διευθύνσεις. Τρέχει ως post-render (βλ. _quarto.yml).

Στις ροές με πλήρες κείμενο αφαιρεί και τα διαδραστικά (OJS). Εκεί δεν
λειτουργούν, και ο κώδικας JavaScript που στο site είναι κρυμμένος θα
εμφανιζόταν ολόκληρος. Στη θέση τους μπαίνει σύνδεσμος προς το άρθρο.
Οι μαθηματικοί τύποι: βλ. feed_math.py.
"""
import os
import pathlib
import re
import sys

sys.dont_write_bytecode = True
from feed_math import replace_math

SITE = "https://www.stochastika.com/"
out = pathlib.Path(os.environ.get("QUARTO_PROJECT_OUTPUT_DIR", "_site"))
DIV = re.compile(r"<div\b[^>]*>|</div>")
OPEN = re.compile(r'<div class="(?:ix-panel|cell)"[^>]*>')
NOTE = {
    "en": ("Interactive element", "open it in the original post"),
    "el": ("Διαδραστικό στοιχείο", "ανοίξτε το στο αρχικό άρθρο"),
}


def div_end(html, start):
    """Θέση αμέσως μετά το </div> που κλείνει το <div> στη θέση start."""
    depth = 0
    for m in DIV.finditer(html, start):
        depth += -1 if m.group() == "</div>" else 1
        if depth == 0:
            return m.end()
    raise ValueError("μη ισορροπημένα <div> στη ροή")


def strip_interactive(html, link, lang):
    parts, pos, last_note = [], 0, False
    while m := OPEN.search(html, pos):
        end = div_end(html, m.start())
        block = html[m.start():end]
        if "ojs-cell-" not in block:
            # κελί R: μένει ως έχει
            parts.append(html[pos:end])
            pos, last_note = end, False
            continue
        between = html[pos:m.start()]
        parts.append(between)
        if between.strip():
            last_note = False
        # μόνο ό,τι βλέπει ο αναγνώστης αφήνει σημείωση, όχι οι βοηθητικές συναρτήσεις
        visible = "ix-panel" in m.group() or 'data-nodetype="expression"' in block
        if visible and not last_note:
            label, text = NOTE[lang]
            title = re.search(r'<div class="ix-title">\s*<p>(.*?)</p>', block, re.S)
            name = f"{label}: {title.group(1)}" if title else label
            parts.append(f'<p><em>{name} (<a href="{link}">{text}</a>).</em></p>\n')
            last_note = True
        pos = end
    return "".join(parts) + html[pos:]


def clean_item(m, lang):
    item = m.group()
    if "ojs-cell-" not in item:
        return item
    link = re.search(r"<link>(.*?)</link>", item).group(1)
    return re.sub(
        r"(<!\[CDATA\[)(.*?)(\]\]>)",
        lambda c: c.group(1) + strip_interactive(c.group(2), link, lang) + c.group(3),
        item,
        flags=re.S,
    )


for f in out.glob("*/*.xml"):
    text = f.read_text(encoding="utf-8")
    new = re.sub(r'(href|src)="(?:\.\./){3}', lambda m: f'{m.group(1)}="{SITE}', text)
    # /x/index.html ανακατευθύνει στο /x/: το R-bloggers δεν δέχεται ανακατευθύνσεις
    new = re.sub(rf'(href="{SITE}[^"#]*/)index\.html', r"\1", new)
    lang = "el" if f.parent.name == "el" else "en"
    new = re.sub(r"<item>.*?</item>", lambda m: clean_item(m, lang), new, flags=re.S)
    new = replace_math(new, out, SITE)
    if new != text:
        f.write_text(new, encoding="utf-8")
        print(f"fix_feed_links: {f}")
