"""
STEP 04 - Run the extraction for one or more models over a list of PDFs (THIS SPENDS API MONEY).

    .venv/bin/python 04_run_extraction.py --dry-run                           # show the plan, no API calls
    .venv/bin/python 04_run_extraction.py --models haiku --limit 1            # smoke test, a cent or two
    .venv/bin/python 04_run_extraction.py --models haiku sonnet --max-cost 5  # the 20 sample PDFs, two models

Reads a PDF list (default config/validation_sample.csv, columns year,file_name), runs
bcs.extract.extract() for every (model, PDF) pair and writes
    runs/<model id>/<year>/<pdf stem>.json    one extraction per run (data + usage + retry log + page check)
    runs/cost_log.csv                         one row per run: tokens, estimated cost, seconds, attempts, errors
Safe to interrupt and re-run: existing outputs are skipped. --max-cost stops *starting* new PDFs once the
logged spend reaches the cap (PDFs already in flight still finish).
Models run one after another; PDFs within a model run in parallel (--workers).
--batch uses the Batch API instead (half price, resumable, see bcs/batch.py); it needs --confirm-spend above 25 PDFs.
In the cost log a batch run has "batch" in the error column (no per-PDF seconds).
--effort only applies to Sonnet/Opus/Fable (Haiku uses forced tool use and no effort setting).
Cost in the log is an ESTIMATE from token counts and list prices (bcs/config.py); compare with the Console.
"""
import argparse, csv, sys, threading, time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from bcs import config

LOG_HEADER = ["model", "effort", "year", "file_name", "attempts", "input", "cache_write", "cache_read",
              "output", "cost_usd", "secs", "still_missing", "error"]

def attempts_cost(model, attempts):
    """Sum the estimated cost over every API request (attempt); Haiku's long-prompt rate is decided per request.
    Batch API requests are billed at half price (config.BATCH_DISCOUNT)."""
    return sum(config.request_cost(model, a) * (config.BATCH_DISCOUNT if a.get("batch") else 1) for a in attempts)

def run_batch(a, rows, todo):
    """Batch API mode: one batch per stage (bcs/batch.py); logs one cost row per PDF when it completes."""
    from bcs import batch                        # imported late: needs the API key and the schema
    n = len(todo)                                # PDF x model runs still to do
    if n > 25 and not a.confirm_spend:
        sys.exit(f"{n} PDFs would be submitted to the Batch API. Re-run with --confirm-spend to start (cost estimate: "
                 "see 05_estimate_cost.py, about half the standard price).")
    log_path = config.RUNS_DIR / "cost_log.csv"
    new_log = not log_path.exists()
    f = open(log_path, "a", newline=""); w = csv.writer(f)
    if new_log:
        w.writerow(LOG_HEADER)
    tag = Path(a.list).stem + (f"_{a.effort}" if a.effort else "")
    total = {"usd": 0.0}
    for mk in a.models:
        def on_done(it, usage, attempts, report, mk=mk):
            cost = attempts_cost(config.MODELS[mk], attempts); total["usd"] += cost
            w.writerow([config.MODELS[mk], a.effort or "", it["year"], it["file_name"], len(attempts), usage["input_tokens"],
                        usage["cache_creation_input_tokens"], usage["cache_read_input_tokens"], usage["output_tokens"],
                        f"{cost:.5f}", "", report["still_missing_count"], "batch"])
            f.flush()
        res = batch.run(mk, rows, tag, a.effort, on_done, temperature=a.temperature)
        print(f"{config.MODELS[mk]}: {res['complete']} of {res['pdfs']} PDFs complete; logged spend ${total['usd']:.2f}")

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--models", nargs="+", default=["haiku"], choices=list(config.MODELS))
    ap.add_argument("--list", default=str(config.SAMPLE_LIST), help="CSV with columns year,file_name")
    ap.add_argument("--effort", default=None, choices=["low", "medium", "high"], help="non-Haiku models only")
    ap.add_argument("--temperature", type=float, default=None,
                    help="sampling temperature (e.g. 0 for the most repeatable answers); left out of the request if not "
                         "given, since not every model accepts it. Try --limit 1 first")
    ap.add_argument("--workers", type=int, default=3)
    ap.add_argument("--max-cost", type=float, default=None, help="USD cap on logged spend")
    ap.add_argument("--limit", type=int, default=None, help="only the first N PDFs (smoke test)")
    ap.add_argument("--batch", action="store_true", help="use the Batch API (half price, results within hours); resumable")
    ap.add_argument("--confirm-spend", action="store_true", help="required for a batch run of more than 25 PDFs")
    ap.add_argument("--dry-run", action="store_true")
    a = ap.parse_args()
    if a.batch and a.max_cost is not None:
        # run_batch has no spend cap (batches are submitted whole), so refuse instead of silently ignoring it
        sys.exit("--max-cost does not apply to --batch runs; use --limit to bound a batch, or drop --max-cost.")

    rows = list(csv.DictReader(open(a.list)))
    if a.limit:
        rows = rows[:a.limit]
    missing = [r["file_name"] for r in rows if not (config.PDF_DIRS[r["year"]] / r["file_name"]).exists()]
    if missing:
        sys.exit(f"PDF(s) not found: {missing[:3]}")
    config.RUNS_DIR.mkdir(exist_ok=True)
    log_path = config.RUNS_DIR / "cost_log.csv"
    new_log = not log_path.exists()
    spent = {"usd": 0.0 if new_log else sum(float(r["cost_usd"]) for r in csv.DictReader(open(log_path)))}
    lock = threading.Lock()

    todo = []                                    # (model key, row, output folder) not yet done
    for mk in a.models:
        for r in rows:
            out = config.RUNS_DIR / config.MODELS[mk] / r["year"]
            if not (out / (Path(r["file_name"]).stem + ".json")).exists():
                todo.append((mk, r, out))
    print(f"{len(rows)} PDFs x {len(a.models)} models; {len(todo)} runs still to do; logged spend so far ${spent['usd']:.2f}")
    if a.dry_run:
        return

    if a.batch:
        run_batch(a, rows, todo)
        return
    from bcs import extract                      # imported late: needs the API key and the schema
    f = open(log_path, "a", newline="")
    w = csv.writer(f)
    if new_log:
        w.writerow(LOG_HEADER)

    def work(item):
        mk, r, out = item
        with lock:
            if a.max_cost is not None and spent["usd"] >= a.max_cost:
                return
        pdf = config.PDF_DIRS[r["year"]] / r["file_name"]
        t0 = time.time()
        try:
            usage, attempts, report = extract.extract(pdf, out, config.MODELS[mk], a.effort, a.temperature)
            cost, err = attempts_cost(config.MODELS[mk], attempts), ""
        except Exception as e:                   # log and continue; a re-run retries failed PDFs
            usage = dict(input_tokens=0, cache_creation_input_tokens=0, cache_read_input_tokens=0, output_tokens=0)
            attempts, report, cost, err = [], {"still_missing_count": ""}, 0.0, f"{type(e).__name__}: {str(e)[:150]}"
        with lock:
            spent["usd"] += cost
            w.writerow([config.MODELS[mk], a.effort or "", r["year"], r["file_name"], len(attempts),
                        usage["input_tokens"], usage["cache_creation_input_tokens"], usage["cache_read_input_tokens"],
                        usage["output_tokens"], f"{cost:.5f}", round(time.time() - t0), report["still_missing_count"], err])
            f.flush()
            print(f"{config.MODELS[mk]:<18} {r['year']} {r['file_name'][:44]:<44} ${cost:.4f} (total ${spent['usd']:.2f}) {err}", flush=True)

    for mk in a.models:                          # one model at a time (bcs.extract keeps per-model settings)
        with ThreadPoolExecutor(a.workers) as ex:
            list(ex.map(work, [t for t in todo if t[0] == mk]))
    print(f"done. logged spend ${spent['usd']:.2f}")

if __name__ == "__main__":
    main()
