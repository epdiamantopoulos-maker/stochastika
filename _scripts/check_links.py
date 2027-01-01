"""Έλεγχος των εξωτερικών συνδέσμων του blog.

Μαζεύει κάθε http(s) διεύθυνση από τα πηγαία αρχεία και τη δοκιμάζει.
  ΣΠΑΣΜΕΝΟΣ: 404, 410, άγνωστο DOI ή ιστότοπος που δεν υπάρχει. Ο έλεγχος αποτυγχάνει.
  ΑΒΕΒΑΙΟΣ:  ο ιστότοπος αρνείται αυτόματες επισκέψεις ή δεν απαντά. Θέλει ματιά από άνθρωπο.
Τα DOI ελέγχονται στο μητρώο του doi.org, επειδή πολλοί εκδότες μπλοκάρουν τα προγράμματα.
Χρήση: python3 _scripts/check_links.py
"""
import html, json, os, re, socket, sys, time
import urllib.error, urllib.parse, urllib.request
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SKIP_DIRS = {"_site", "_video", "_freeze", "_scripts", ".github", ".git", ".quarto", "node_modules"}
SKIP_URLS = ("http://search.yahoo.com/mrss/",)      # ονομασία XML, όχι σελίδα
URL = re.compile(r"""https?://[^\s"'<>`\]}\\]+""")
UA = "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/130.0 Safari/537.36"


def clean(u):
    u = html.unescape(u)
    while u.endswith(")") and u.count(")") > u.count("("):   # κλείσιμο συνδέσμου Markdown
        u = u[:-1]
    if ")" in u and u.count(")") > u.count("("):
        u = u[:u.index(")")]
    return u.rstrip(".,;:·*")


def collect():
    found = {}
    for p in ROOT.rglob("*"):
        rel = p.relative_to(ROOT)
        if p.suffix not in {".qmd", ".yml", ".html", ".json", ".R"} or SKIP_DIRS & set(rel.parts):
            continue
        for m in URL.findall(p.read_text(encoding="utf8", errors="ignore")):
            u = clean(m)
            if "${" not in u and "." in urllib.parse.urlsplit(u).netloc and not u.startswith(SKIP_URLS):
                found.setdefault(u, set()).add(str(rel))
    return found


def get(url, accept="text/html,*/*;q=0.8"):
    url = urllib.parse.quote(url, safe=":/?#[]@!$&'()*+,;=%~")
    req = urllib.request.Request(url, headers={"User-Agent": UA, "Accept": accept, "Accept-Language": "el,en;q=0.8"})
    with urllib.request.urlopen(req, timeout=30) as r:
        return r.status, r.geturl(), r.read(200_000).decode("utf8", "ignore")


def check(url):
    doi = re.match(r"https?://(?:dx\.)?doi\.org/(10\..+)", url)
    target = "https://doi.org/api/handles/" + doi[1] if doi else url
    why = ""
    for attempt in range(3):
        try:
            _, final, body = get(target)
            if doi:
                ok = json.loads(body).get("responseCode") == 1
                return ("ΕΝΤΑΞΕΙ", title_of_doi(doi[1])) if ok else ("ΣΠΑΣΜΕΝΟΣ", "άγνωστο DOI")
            t = re.search(r"<title[^>]*>(.*?)</title>", body, re.S | re.I)
            note = " ".join(html.unescape(t[1]).split())[:90] if t else ""
            if final.rstrip("/") != url.rstrip("/"):
                note += f"  → {final}"
            return "ΕΝΤΑΞΕΙ", note
        except urllib.error.HTTPError as e:
            if e.code in (404, 410):
                return "ΣΠΑΣΜΕΝΟΣ", f"HTTP {e.code}"
            why = f"HTTP {e.code}"
        except urllib.error.URLError as e:
            if isinstance(e.reason, socket.gaierror) and attempt == 2:
                return "ΣΠΑΣΜΕΝΟΣ", "ο ιστότοπος δεν βρέθηκε"
            why = str(e.reason)
        except Exception as e:                       # timeout, διακοπή σύνδεσης
            why = f"{type(e).__name__}: {e}"
        time.sleep(4 * (attempt + 1))
    return "ΑΒΕΒΑΙΟΣ", why


def title_of_doi(doi):
    try:
        m = json.loads(get(f"https://api.crossref.org/works/{urllib.parse.quote(doi)}", "application/json")[2])["message"]
        return f"{m['title'][0]} ({m['author'][0]['family']}, {m['issued']['date-parts'][0][0]})"
    except Exception:
        return ""


def main():
    found = collect()
    with ThreadPoolExecutor(6) as ex:
        res = dict(zip(found, ex.map(check, found)))
    lines = [f"# Εξωτερικοί σύνδεσμοι: {len(found)}", ""]
    for state in ("ΣΠΑΣΜΕΝΟΣ", "ΑΒΕΒΑΙΟΣ", "ΕΝΤΑΞΕΙ"):
        some = sorted(u for u in found if res[u][0] == state)
        lines += [f"## {state}: {len(some)}", ""]
        for u in some:
            lines.append(f"- {u}  {res[u][1]}")
            if state != "ΕΝΤΑΞΕΙ":
                lines += [f"  - {f}" for f in sorted(found[u])]
        lines.append("")
    text = "\n".join(lines)
    print(text)
    if os.environ.get("GITHUB_STEP_SUMMARY"):
        Path(os.environ["GITHUB_STEP_SUMMARY"]).write_text(text, encoding="utf8")
    sys.exit(any(s == "ΣΠΑΣΜΕΝΟΣ" for s, _ in res.values()))


if __name__ == "__main__":
    main()
