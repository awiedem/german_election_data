"""Free OCR pass for the column check: position of every printed number, one tsv per page image."""
import concurrent.futures as cf, glob, os, subprocess, time
os.makedirs("tsv", exist_ok=True); os.environ["OMP_THREAD_LIMIT"] = "1"
def one(p):
    o = "tsv/" + os.path.basename(p)[:-4]
    if not os.path.exists(o + ".tsv"):
        t = subprocess.run(["/opt/homebrew/bin/tesseract", p, "-", "--psm", "11", "-c", "tessedit_char_whitelist=0123456789.,()-", "tsv"], capture_output=True, text=True).stdout
        open(o + ".tmp", "w").write(t); os.replace(o + ".tmp", o + ".tsv")
while True:
    ended = "ENDED" in open("haiku.log").read(); L = [p for p in glob.glob("png/*.png") if time.time() - os.path.getmtime(p) > 20 or ended]
    with cf.ThreadPoolExecutor(max(2, os.cpu_count() - 3)) as ex: list(ex.map(one, L))
    if ended and len(glob.glob("tsv/*.tsv")) >= len(glob.glob("png/*.png")): break
    time.sleep(10)
print("OCRDONE", len(glob.glob("tsv/*.tsv")), flush=True)
