"""Κανονικές διευθύνσεις (canonical) και sitemap χωρίς ανακατευθύνσεις.

Το Cloudflare Pages ανακατευθύνει (308) το /x/index.html στο /x/ και το
/x.html στο /x. Το Quarto όμως γράφει στο sitemap.xml τις διευθύνσεις με
index.html και .html, οπότε το Google Search Console τις αναφέρει ως
«Σελίδα με ανακατεύθυνση», και επειδή καμία σελίδα δεν δηλώνει κανονική
διεύθυνση, βλέπει διπλότυπα («Διπλότυπη χωρίς κανονική σελίδα»).

Το script, που τρέχει ως post-render (βλ. _quarto.yml):
1. γράφει στο sitemap.xml τις τελικές διευθύνσεις (/x/ και /x),
2. προσθέτει σε κάθε σελίδα <link rel="canonical"> με την τελική διεύθυνσή της.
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

# 2. canonical σε κάθε σελίδα HTML (εκτός από τη σελίδα 404)
n = 0
for f in out.rglob("*.html"):
    rel = f.relative_to(out).as_posix()
    if rel == "404.html" or rel.startswith("site_libs/"):
        continue
    html = f.read_text(encoding="utf-8")
    if 'rel="canonical"' in html or "</head>" not in html:
        continue
    tag = f'<link rel="canonical" href="{SITE}{pretty(rel)}">\n'
    f.write_text(html.replace("</head>", tag + "</head>", 1), encoding="utf-8")
    n += 1
print(f"seo_canonical: canonical σε {n} σελίδες")
