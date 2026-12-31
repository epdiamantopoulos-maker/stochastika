"""Σύνδεσμοι σειράς στο τέλος κάθε άρθρου (post-render, βλ. _quarto.yml).

1. Το «Επόμενο άρθρο: τίτλος» γίνεται σύνδεσμος μόλις δημοσιευτεί το επόμενο
   άρθρο. Μέχρι τότε μένει απλό κείμενο, για να μην οδηγεί σε σελίδα 404.
2. Από κάτω μπαίνουν σύνδεσμοι προς το προηγούμενο άρθρο και προς την ενότητα
   του μαθήματος (assets/courses.json).

Η σειρά είναι αυτή των ημερομηνιών. Τρέχει πριν από το seo_canonical.py, που
δίνει στους συνδέσμους την τελική τους μορφή.
"""
import html
import json
import os
import pathlib
import re

root = pathlib.Path(__file__).resolve().parent.parent
out = pathlib.Path(os.environ.get("QUARTO_PROJECT_OUTPUT_DIR", root / "_site"))
TXT = {
    "el": ("Επόμενο άρθρο", "Προηγούμενο άρθρο", "Όλη η ενότητα"),
    "en": ("Next (?:post|article)", "Previous post", "The whole unit"),
}
where = {}
for c in json.loads((root / "assets/courses.json").read_text(encoding="utf-8")):
    for i, u in enumerate(c["units"], 1):
        for slug in u["posts"]:
            where[slug] = (f'{c["page"]}.html#{c["anchor"]}{i}', u)

count = 0
for lang, (nxt, prev, unit) in TXT.items():
    posts = []
    for f in root.glob(f"{lang}/posts/*/index.qmd"):
        head = f.read_text(encoding="utf-8").split("\n---", 1)[0]
        if re.search(r"^draft:\s*true", head, flags=re.M):
            continue
        date = re.search(r'^date:\s*"?(\d{4}-\d{2}-\d{2})', head, flags=re.M)
        title = re.search(r'^title:\s*"(.*)"\s*$', head, flags=re.M)
        if date and title:
            posts.append((date.group(1), f.parent.name, title.group(1)))
    posts.sort()
    for i, (_, slug, _) in enumerate(posts):
        page = out / lang / "posts" / slug / "index.html"
        if not page.exists():
            continue
        text = page.read_text(encoding="utf-8")
        if 'class="st-series"' in text:
            continue
        links = []
        if i:
            links.append(f'{prev}: <a href="../{posts[i - 1][1]}/index.html">{html.escape(posts[i - 1][2])}</a>')
        if slug in where:
            url, u = where[slug]
            links.append(f'{unit}: <a href="../../{url}">{html.escape(u[lang])}</a>')
        nav = '<p class="st-series">' + "<br>".join(links) + "</p>" if links else ""
        m = None
        for m in re.finditer(rf"<p><strong>{nxt}:</strong>\s*<em>(.*?)</em></p>", text, flags=re.S):
            pass
        if m:
            line = m.group(0)
            if i + 1 < len(posts):
                line = line.replace("<em>", f'<a href="../{posts[i + 1][1]}/index.html"><em>', 1).replace("</em></p>", "</em></a></p>")
            text = text[: m.start()] + line + "\n" + nav + text[m.end():]
        elif "</main>" in text:
            text = text.replace("</main>", nav + "\n</main>", 1)
        page.write_text(text, encoding="utf-8")
        count += 1
print(f"series_links: {count} σελίδες")
