"""Vision-model pilot for the BW and SH council scans: 20 pages x 6 models through OpenRouter, hard cost stop.
Usage: python3 code/07_vision_pilot.py OUTDIR   (key read from ~/.openrouter_api_key)"""
import base64, concurrent.futures as cf, glob, json, os, subprocess, sys, threading, time, urllib.request
OUT = sys.argv[1]; os.makedirs(OUT, exist_ok=True); CAP = 4.0
KEY = os.environ.get("OPENROUTER_API_KEY") or open(os.path.expanduser("~/.openrouter_api_key")).read().strip()
MODELS = {"anthropic/claude-sonnet-5.5": "low", "anthropic/claude-haiku-5.5": "low", "google/gemini-3.1-pro-preview": "low",
          "google/gemini-3.1-flash-lite": "minimal", "google/gemini-3.6-flash": "minimal", "qwen/qwen3.7-plus": None}
COL = {  # layout -> (column labels, printed lines per unit)
 "bw75L": ([str(i) for i in range(1, 10)], "abs,pct"), "bw75R": ([str(i) for i in range(10, 25)], "abs,pct"),
 "bw80L": ([str(i) for i in range(1, 9)], "abs,pct"), "bw80R": ([str(i) for i in range(9, 24)], "abs,pct"),
 "bw84L": ([str(i) for i in range(1, 10)], "abs,pct"), "bw84R": ([str(i) for i in range(10, 25)], "abs,pct"),
 "sh74": (["eligible", "voters", "invalid", "valid", "CDU", "SPD", "FDP", "SSW", "DKP", "GPD", "Waehlergruppen", "Einzelbewerber"], "abs,pct,seats"),
 "sh78L": (["eligible", "ohne_Wahlschein", "mit_Wahlschein", "voters", "Wahlschein_zus", "Wahlschein_pers", "Briefwahl", "invalid"], "abs,pct"),
 "sh78R": (["valid", "CDU", "SPD", "FDP", "SSW", "NPD", "DKP", "DMP", "KBW", "Waehlergruppen", "Einzelbewerber"], "abs,pct,seats"),
 "sh82R": (["valid", "CDU", "SPD", "FDP", "GRL", "SSW", "DKP", "GR", "SON", "Waehlergruppen", "Einzelbewerber"], "abs,pct,seats")}
PAGES = [("C17_bw_gr_1975", 50, "bw75L"), ("C17_bw_gr_1975", 51, "bw75R"), ("C17_bw_gr_1975", 70, "bw75L"), ("C17_bw_gr_1975", 71, "bw75R"),
 ("C17_bw_gr_1980_B", 170, "bw80L"), ("C17_bw_gr_1980_B", 171, "bw80R"), ("C17_bw_gr_1980_B", 250, "bw80L"), ("C17_bw_gr_1980_B", 251, "bw80R"),
 ("C17_bw_gr_1984_A", 160, "bw84L"), ("C17_bw_gr_1984_A", 161, "bw84R"), ("C17_bw_gr_1984_B", 171, "bw84L"), ("C17_bw_gr_1984_B", 172, "bw84R"),
 ("C17_bw_gr_1984_B", 241, "bw84L"), ("C17_bw_gr_1984_B", 242, "bw84R"),
 ("C19_sh_kw_1974", 30, "sh74"), ("C19_sh_kw_1974", 50, "sh74"), ("C19_sh_kw_1978", 70, "sh78L"), ("C19_sh_kw_1978", 71, "sh78R"),
 ("C19_sh_kw_1982", 70, "sh78L"), ("C19_sh_kw_1982", 71, "sh82R")]
def prompt(lay):
    c, l = COL[lay]; n = "the printed column number" if lay[:2] == "bw" else "the column label"
    cells = ";".join(f"{x}=.." for x in c[:3])
    return (f"This is a scanned page of a German municipal election table. Transcribe every data row as text, no other output, no code fence, no header.\n"
     f"One output line per printed line: code|line|name|{cells};...\n"
     f"Each unit has up to {len(l.split(','))} printed lines; 'line' is one of {l}. Repeat code and name on each line.\n"
     f"Cells are written as label=value separated by semicolons, where label is {n}. The labels on this page are: {', '.join(c)}. List only cells where something other than a dash is printed and omit empty cells and dashes.\n"
     f"Many cells are empty. Decide the label of every number by its horizontal position under the column headings, never by counting. "
     + ("abs = counts, pct = percentages on the line below; numbers in parentheses (Ausgleichssitze) belong to the pct line, keep the parentheses. " if lay[:2] == "bw" else
        "abs = counts, pct = percentages on the second line, seats = third line, seats won; a pair such as 9/ 9 is kept as printed. ")
     + "The code is the printed key number" + (" (Schluesselnummer or Kennziffer, printed at the left or the right edge)" if lay[:2] == "bw" else "") + ", digits only. Leave the name empty if none is printed. "
     "Skip headings without numbers, include totals such as ZUSAMMEN. Copy digits exactly as printed; do not calculate or correct. Drop thousands spaces.")
def image(f, p):
    out = f"{OUT}/{f}_{p}"
    if not glob.glob(out + "*.png"): subprocess.run(["pdftoppm", "-r", "300", "-gray", "-f", str(p), "-l", str(p), "-singlefile", "-png", glob.glob(f"**/{f}.pdf", recursive=True)[0], out], check=True)
    return base64.b64encode(open(out + ".png", "rb").read()).decode()
spent, lock = 0.0, threading.Lock()
def run(model, f, p, lay):
    global spent
    fn = f"{OUT}/{model.split('/')[1]}__{f}__{p}.json"
    if os.path.exists(fn): return
    if spent > CAP: print("cost stop", fn); return
    body = {"model": model, "max_tokens": 24000, "usage": {"include": True}, "messages": [{"role": "user", "content": [
        {"type": "image_url", "image_url": {"url": "data:image/png;base64," + IMG[f, p]}}, {"type": "text", "text": prompt(lay)}]}]}
    body["reasoning"] = {"effort": MODELS[model]} if MODELS[model] else {"enabled": False}
    t = time.time(); r = None
    for k in range(3):
        try:
            rq = urllib.request.Request("https://openrouter.ai/api/v1/chat/completions", json.dumps(body).encode(), {"Authorization": "Bearer " + KEY, "Content-Type": "application/json"})
            r = json.load(urllib.request.urlopen(rq, timeout=120))
            if "choices" in r: break
            print(model, p, str(r)[:200])
        except urllib.error.HTTPError as e: print(model, f, p, e.code, e.read()[:200]); r = None
        except Exception as e: print(model, f, p, type(e).__name__); r = None
        time.sleep(5)
    if not r or "choices" not in r: return
    u = r.get("usage", {}); c = u.get("cost") or 0
    with lock: spent += c
    json.dump({"model": model, "file": f, "page": p, "layout": lay, "cost": c, "in": u.get("prompt_tokens"), "out": u.get("completion_tokens"), "secs": round(time.time() - t),
               "finish": r["choices"][0].get("finish_reason"), "text": r["choices"][0]["message"].get("content") or ""}, open(fn, "w"), ensure_ascii=False)
IMG = {(f, p): image(f, p) for f, p, _ in PAGES}
if "--render" in sys.argv: sys.exit()
# one cheap page per model first, then the rest
with cf.ThreadPoolExecutor(6) as ex: list(ex.map(lambda m: run(m, *PAGES[14]), MODELS))
print("after first page: $%.3f" % spent)
with cf.ThreadPoolExecutor(8) as ex: list(ex.map(lambda a: run(a[0], *a[1]), [(m, p) for p in PAGES for m in MODELS]))
print("total this run: $%.3f" % spent)
