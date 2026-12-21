"""
STEP 05 - Estimate what a run will cost BEFORE running it (the token counts are free; nothing is generated).

    .venv/bin/python 05_estimate_cost.py                 # counts input tokens (free API endpoint), then prices the plans
    .venv/bin/python 05_estimate_cost.py --skip-count    # reuse the token counts recorded below (no API calls)

Part 1  Input tokens per PDF and model via the token-counting endpoint (free): the prompt + schema (the cached
        prefix, same for every PDF) and the PDF itself.
Part 2  A cost model with an ASSUMED output size. The earlier 582-field schema produced ~13.7K output tokens per
        PDF (about 23 per field); this schema has 177-158 applicable fields, so ~4.5K is assumed, with a
        pessimistic 8K shown too. The assumption is replaced by measured numbers after the first pilot
        (runs/cost_log.csv). Prices: bcs/config.py (list prices; Haiku cache-read price assumed).
"""
import argparse, base64, csv, sys
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from bcs import config

ap = argparse.ArgumentParser(); ap.add_argument("--skip-count", action="store_true")
args = ap.parse_args()

# ---------- part 1: token counts (recorded values are filled in after a counting run) ----------
sample = list(csv.DictReader(open(config.SAMPLE_LIST)))
PREFIX_TOK, PDF_TOK = {}, {}
if not args.skip_count:
    import anthropic
    config.load_env()
    client = anthropic.Anthropic(); tool = config.load_tool()
    ex = {y: next(r["file_name"] for r in sample if r["year"] == y) for y in ("2005", "2010")}
    for key, model in config.MODELS.items():
        kw = dict(model=model, tools=[tool])
        if model.startswith("claude-haiku"):                  # forced tool choice only works on Haiku
            kw["tool_choice"] = {"type": "tool", "name": "record_survey"}
        prefix = client.messages.count_tokens(messages=[{"role": "user", "content": config.PROMPT}], **kw).input_tokens
        PREFIX_TOK[model] = prefix
        for year, fn in ex.items():
            data = base64.standard_b64encode((config.PDF_DIRS[year] / fn).read_bytes()).decode()
            n = client.messages.count_tokens(messages=[{"role": "user", "content": [
                {"type": "document", "source": {"type": "base64", "media_type": "application/pdf", "data": data}},
                {"type": "text", "text": config.PROMPT}]}], **kw).input_tokens
            PDF_TOK[(model, year)] = n - prefix
            print(f"{model:<20} {year}: total {n:>7,}  = prompt+schema {prefix:>7,} + PDF {n - prefix:>7,}")
else:
    sys.exit("no recorded counts yet: run once without --skip-count")

# ---------- part 2: cost model ----------
OUT = {"expected": 4_500, "pessimistic": 8_000}      # ASSUMED visible output tokens per PDF
RETRY = 1.05                                          # +5% for retry rounds

def pdf_cost(model, year, out, haiku_long=False):
    """Warm-cache cost of one PDF: schema+prompt read from cache, PDF written to cache, output."""
    p = config.PRICE[model]
    if model == "claude-haiku-5-5" and haiku_long:
        p = config.PRICE_HAIKU_LONG
    return (PREFIX_TOK[model] * p[2] + PDF_TOK[(model, year)] * p[1] + 300 * p[0] + out * p[3] * RETRY) / 1e6

n_by_year = {y: sum(1 for r in sample if r["year"] == y) for y in ("2005", "2010")}
print(f"\nEstimated cost on the {sum(n_by_year.values())} sample PDFs ({n_by_year}), warm cache, standard pricing:")
print(f"{'model':<20}{'per PDF (expected)':>20}{'20 PDFs expected':>20}{'20 PDFs pessimistic':>22}")
for m in config.MODELS.values():
    row = []
    for out in OUT.values():
        row.append(sum(n * pdf_cost(m, y, out) for y, n in n_by_year.items()))
    per = row[0] / sum(n_by_year.values())
    print(f"{m:<20}{'$%.3f' % per:>20}{'$%.2f' % row[0]:>20}{'$%.2f' % row[1]:>22}")
print("\nThe first PDF of each model/day also pays to write the schema+prompt to the cache (one-off, a few cents).")
