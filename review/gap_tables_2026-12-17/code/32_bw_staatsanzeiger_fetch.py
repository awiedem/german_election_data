"""Fetch Staatsanzeiger election pages listed in urls.txt; save gzipped HTML to pages/. Resumable."""
import gzip, os, subprocess, sys, time, urllib.request
os.makedirs("pages", exist_ok=True)
urls = [u.strip() for u in open("urls.txt") if u.strip()]
JS = os.path.expanduser("~/.local/bin/jobstatus")
def js(*a): subprocess.run([JS, "set", "sa_bw_mayors", *a], check=False)
js("--project", "gerda", "--task", "Fetch Staatsanzeiger BW mayoral election pages", "--total", str(len(urls)), "--unit", "pages", "--log", os.path.abspath("fetch.log"))
fail = 0
for i, u in enumerate(urls, 1):
    f = "pages/" + u.rstrip("/").split("/")[-1] + ".html.gz"
    if not os.path.exists(f) or os.path.getsize(f) < 1000:
        for t in range(4):
            try:
                r = urllib.request.urlopen(urllib.request.Request(u, headers={"User-Agent": "Mozilla/5.0 (research data collection)"}), timeout=30)
                body = r.read()
                if len(body) < 20000 or b"election" not in body: raise ValueError(f"short page, {len(body)} bytes")
                with gzip.open(f, "wb") as g: g.write(body)
                break
            except Exception as e:
                print("ERR", u, e, flush=True); time.sleep(10 * (t + 1))
        else:
            fail += 1
        time.sleep(2)
    if i % 25 == 0 or i == len(urls):
        js("--done", str(i)); print(i, "done", fail, "failed", flush=True)
js("--done", str(len(urls)), "--state", "finished" if fail == 0 else "failed", "--note", f"{fail} pages failed")
