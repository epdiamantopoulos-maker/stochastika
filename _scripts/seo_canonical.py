"""Κανονικές διευθύνσεις (canonical) και sitemap χωρίς ανακατευθύνσεις.

Το Cloudflare Pages ανακατευθύνει (308) το /x/index.html στο /x/ και το
/x.html στο /x. Το Quarto όμως γράφει στο sitemap.xml τις διευθύνσεις με
index.html και .html, οπότε το Google Search Console τις αναφέρει ως
«Σελίδα με ανακατεύθυνση», και επειδή καμία σελίδα δεν δηλώνει κανονική
διεύθυνση, βλέπει διπλότυπα («Διπλότυπη χωρίς κανονική σελίδα»).

Το script, που τρέχει ως post-render (βλ. _quarto.yml):
1. γράφει στο sitemap.xml τις τελικές διευθύνσεις (/x/ και /x),
2. προσθέτει σε κάθε σελίδα <link rel="canonical"> με την τελική διεύθυνσή της,
3. δηλώνει με hreflang ότι οι σελίδες el/… και en/… με την ίδια διαδρομή
   είναι μεταφράσεις η μία της άλλης,
4. γράφει τους εσωτερικούς συνδέσμους στην τελική μορφή (x/index.html → x/,
   x.html → x), ώστε το Google να μη βρίσκει ανακατευθύνσεις ακολουθώντας τους.
"""
import os
import pathlib
import re

out = pathlib.Path(os.environ.get("QUARTO_PROJECT_OUTPUT_DIR", "_site"))
cfg = pathlib.Path("_quarto.yml").read_text(encoding="utf-8")
SITE = re.search(r'site-url:\s*"?([^"\s]+)"?', cfg).group(1).rstrip("/")


def pretty(path: str) -> str:
    """el/posts/x/index.html → /el/posts/x/, en/privacy.html → /en/privacy, index.html → /"""
    if path == "index.html":
        return "/"
    if path.endswith("/index.html"):
        return "/" + path[: -len("index.html")]
    if path.endswith(".html"):
        return "/" + path[: -len(".html")]
    return "/" + path


# 1. sitemap
sm = out / "sitemap.xml"
if sm.exists():
    text = sm.read_text(encoding="utf-8")
    new = re.sub(r"<loc>" + re.escape(SITE) + r"/([^<]*)</loc>", lambda m: f"<loc>{SITE}{pretty(m.group(1))}</loc>", text)
    if new != text:
        sm.write_text(new, encoding="utf-8")
        print("seo_canonical: sitemap.xml")

HREF = re.compile(r'href="([^"]*)"')


def pretty_href(m):
    """Σύνδεσμος του ίδιου site προς σελίδα .html → τελική μορφή. Οι υπόλοιποι μένουν ίδιοι."""
    url = m.group(1)
    if url.startswith(("http://", "https://", "//", "mailto:", "#", "data:")) and not url.startswith(SITE + "/"):
        return m.group(0)
    path, sep, frag = url.partition("#")
    path, qsep, query = path.partition("?")
    if "site_libs/" in path or not path.endswith(".html"):
        return m.group(0)
    if path == "index.html":
        path = "./"
    elif path.endswith("/index.html"):
        path = path[: -len("index.html")]
    else:
        path = path[: -len(".html")]
    return f'href="{path}{qsep}{query}{sep}{frag}"'


# 2. canonical σε κάθε σελίδα HTML (εκτός από τη σελίδα 404), και 3. εσωτερικοί σύνδεσμοι
n = links = 0
for f in out.rglob("*.html"):
    rel = f.relative_to(out).as_posix()
    if rel.startswith("site_libs/"):
        continue
    html = f.read_text(encoding="utf-8")
    new = HREF.sub(pretty_href, html)
    links += sum(1 for a, b in zip(HREF.findall(html), HREF.findall(new)) if a != b)
    if rel != "404.html" and 'rel="canonical"' not in new and "</head>" in new:
        tag = f'<link rel="canonical" href="{SITE}{pretty(rel)}">\n'
        lang, _, rest = rel.partition("/")
        if lang in ("el", "en") and rest and (out / ("en" if lang == "el" else "el") / rest).exists():
            for l in ("el", "en"):
                tag += f'<link rel="alternate" hreflang="{l}" href="{SITE}{pretty(l + "/" + rest)}">\n'
            if rest == "index.html":
                tag += f'<link rel="alternate" hreflang="x-default" href="{SITE}/">\n'
        elif rel == "index.html":
            # η δίγλωσση αρχική, που στέλνει τον επισκέπτη στη γλώσσα του
            for l in ("el", "en"):
                tag += f'<link rel="alternate" hreflang="{l}" href="{SITE}/{l}/">\n'
            tag += f'<link rel="alternate" hreflang="x-default" href="{SITE}/">\n'
        new = new.replace("</head>", tag + "</head>", 1)
        n += 1
    if new != html:
        f.write_text(new, encoding="utf-8")
print(f"seo_canonical: canonical σε {n} σελίδες, {links} εσωτερικοί σύνδεσμοι")
