"""Read the BW 1975/80/84 and SH 1974/78/82 council tables with a vision model through OpenRouter (normal mode: batch refuses embedded images).
Usage: python3 10_run_council_scans.py MODEL OUTDIR STOP_USD [PAGELIST.csv]     run in the folder that holds pdf/; key from env OPENROUTER_API_KEY.
STOP_USD counts everything already saved in OUTDIR. Finished pages are skipped, so the script can be restarted."""
import base64, concurrent.futures as cf, csv, glob, json, os, subprocess, sys, threading, time, urllib.request, urllib.error
MODEL, OUT, STOP = sys.argv[1], sys.argv[2], float(sys.argv[3]); os.makedirs(OUT, exist_ok=True); os.makedirs("png", exist_ok=True)
KEY = os.environ["OPENROUTER_API_KEY"].strip(); HERE = os.path.dirname(os.path.abspath(__file__))
src = open(f"{HERE}/07_vision_pilot.py").read(); ns = {}; exec(src[src.index("COL = {"):src.index("PAGES = [")], ns); exec(src[src.index("def prompt("):src.index("def image(")], ns)
# file, first page, last page, parity of left pages, left layout, right layout (page ranges checked by eye against the scans)
VOL = [("C17_bw_gr_1975", 8, 101, 0, "bw75L", "bw75R"), ("C17_bw_gr_1980_A", 12, 327, 0, "bw80L", "bw80R"), ("C17_bw_gr_1980_B", 10, 309, 0, "bw80L", "bw80R"),
       ("C17_bw_gr_1984_A", 14, 291, 0, "bw84L", "bw84R"), ("C17_bw_gr_1984_B", 11, 272, 1, "bw84L", "bw84R"), ("C19_sh_kw_1974", 15, 94, 0, "sh74", "sh74"),
       ("C19_sh_kw_1978", 26, 153, 0, "sh78L", "sh78R"), ("C19_sh_kw_1982", 26, 153, 0, "sh78L", "sh82R")]
ALL = [(f, p, l if p % 2 == par else r) for f, a, b, par, l, r in VOL for p in range(a, b + 1)]
if len(sys.argv) > 4: want = {(r[0], int(r[1])) for r in csv.reader(open(sys.argv[4]))}; ALL = [x for x in ALL if x[:2] in want]
name = MODEL.split("/")[1]; JOB = "gerda-council-" + name; lock = threading.Lock(); bad = []
spent = sum(json.load(open(f))["cost"] for f in glob.glob(f"{OUT}/*.json")); done = 0
def js(*a): subprocess.run([os.path.expanduser("~/.local/bin/jobstatus"), "set", JOB, *map(str, a)], capture_output=True)
js("--project", "gerda", "--task", f"Read council scans with {name}", "--total", len(ALL), "--unit", "pages")
def one(x):
    global spent, done
    f, p, lay = x; fn = f"{OUT}/{f}__{p}.json"
    if not os.path.exists(fn):
        if spent > STOP: bad.append((f, p, "cost stop")); return
        png = f"png/{f}_{p}.png"
        if not os.path.exists(png): subprocess.run(["/opt/homebrew/bin/pdftoppm", "-r", "300", "-gray", "-f", str(p), "-l", str(p), "-singlefile", "-png", f"pdf/{f}.pdf", png[:-4]], check=True)
        body = {"model": MODEL, "max_tokens": 24000, "usage": {"include": True}, "reasoning": {"effort": "low"}, "messages": [{"role": "user", "content": [
            {"type": "image_url", "image_url": {"url": "data:image/png;base64," + base64.b64encode(open(png, "rb").read()).decode()}}, {"type": "text", "text": ns["prompt"](lay)}]}]}
        r = None; t = time.time()
        for k in range(5):
            try:
                rq = urllib.request.Request("https://openrouter.ai/api/v1/chat/completions", json.dumps(body).encode(), {"Authorization": "Bearer " + KEY, "Content-Type": "application/json"})
                r = json.load(urllib.request.urlopen(rq, timeout=240))
                if "choices" in r: break
                err = str(r)[:150]
            except urllib.error.HTTPError as e: err = f"{e.code} {e.read()[:150]}"
            except Exception as e: err = type(e).__name__
            print("retry", f, p, err, flush=True); r = None
            if err.startswith("401") or err.startswith("402") and "in-flight" not in err: break      # a 402 naming in-flight requests clears once those finish
            time.sleep(5 * 2 ** k)
        if not r: bad.append((f, p, err)); return
        u = r.get("usage", {}); c = u.get("cost") or 0; ch = r["choices"][0]
        with lock: spent += c
        json.dump({"model": MODEL, "file": f, "page": p, "layout": lay, "cost": c, "in": u.get("prompt_tokens"), "out": u.get("completion_tokens"), "secs": round(time.time() - t),
                   "finish": ch.get("finish_reason"), "text": ch["message"].get("content") or ""}, open(fn + ".tmp", "w"), ensure_ascii=False); os.replace(fn + ".tmp", fn)
        if ch.get("finish_reason") != "stop": print("finish", f, p, ch.get("finish_reason"), flush=True)
    with lock:
        done += 1
        if done % 20 == 0: js("--done", done); print(time.strftime("%H:%M:%S"), done, "of", len(ALL), "$%.3f" % spent, flush=True)
with cf.ThreadPoolExecutor(int(os.environ.get("THREADS", 16))) as ex:
    for fu in [ex.submit(one, x) for x in ALL]:
        try: fu.result()
        except Exception as e: print("error", repr(e)[:200], flush=True)
js("--done", done, "--state", "finished" if done == len(ALL) else "failed")
print("ENDED pages", done, "of", len(ALL), "cost $%.3f" % spent, "missing", bad[:20], flush=True)
