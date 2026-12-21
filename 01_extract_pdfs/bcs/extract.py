"""
Extract one BCS PDF with validate-and-retry (library module; run it through 04_run_extraction.py).

    from bcs import extract
    usage, attempts, report = extract.extract(pdf_path, out_dir, model="claude-haiku-5-5", effort=None)

Pass 1  full extraction: PDF + PROMPT (config/extraction_prompt.txt), answer via the record_survey tool (schema in schema/).
Check   - a section returned as a JSON *string*  -> try json.loads to recover it; any other string is dropped
        - tool input empty / output cut off / fewer than MIN_TOP_KEYS top-level keys / field names flattened to the
          top level -> repeat pass 1 (at most MAX_FULL_RETRIES times)
        - leaf keys absent from the answer (ignoring fields that belong only to the other form year)
Retry   re-ask for ONLY the sections with absent keys, using the SAME tool and document block so the
        PDF prefix is a cache read; fill absent leaves from the answer (existing values are never
        overwritten). At most MAX_RETRIES rounds; stops early if a round fills nothing. Leaves still
        absent are listed in report["still_missing"] (the R post-processing flags them key_missing).
Output  <out_dir>/<pdf stem>.json = {model, effort, usage (summed over attempts), attempts[], report{}, data{}}

The same helpers (request_params, retry_text, fill_from, finalize ...) are used by bcs/batch.py for the Batch API.
"""
import base64, json, sys, time
from pathlib import Path

import anthropic

from bcs import config, page_check
from bcs.schema_util import META, SCHEMA, is_wrapped, leaf_paths, applicable

config.load_env()                      # ANTHROPIC_API_KEY from .env

MAX_RETRIES = 2
MAX_FULL_RETRIES = 2
MAX_EXTRA_KEYS = 3          # more unknown top-level keys than this = flattened answer
MIN_TOP_KEYS = len(SCHEMA["properties"]) - 3   # fewer top-level keys than this = failed pass, repeat the whole request
client = anthropic.Anthropic()
TOOL = config.load_tool()
PROMPT = config.PROMPT

LEAVES = list(leaf_paths())  # every (path tuple, description) the schema defines

def get(data, path):
    """Walk `path` (tuple of keys) into nested dicts. Returns (found, value)."""
    d = data
    for k in path:
        if not isinstance(d, dict) or k not in d:
            return False, None
        d = d[k]
    return True, d

def put(data, path, val):
    """Set data[path] = val, creating parents, but never overwrite an existing value."""
    d = data
    for k in path[:-1]:
        d = d.setdefault(k, {})
        if not isinstance(d, dict):
            return
    d.setdefault(path[-1], val)          # never overwrite an existing value

# ---------------- API calls ----------------
def doc_message(pdf, text):
    """User message = the PDF (as a cacheable document block) followed by the instruction text."""
    data = base64.standard_b64encode(Path(pdf).read_bytes()).decode()
    return [{"role": "user", "content": [
        {"type": "document", "source": {"type": "base64", "media_type": "application/pdf", "data": data},
         "cache_control": {"type": "ephemeral"}},          # tools+PDF become the cached prefix for retries
        {"type": "text", "text": text}]}]

MODEL_ID, EFFORT, TEMPERATURE = config.DEFAULT_MODEL, None, None   # set per run by extract(); EFFORT only used for non-Haiku models

def request_params(pdf, text, model, effort=None, temperature=None):
    """The messages-API arguments for one request (used by the streamed call() and by the Batch API requests)."""
    kw = dict(model=model, max_tokens=16000, tools=[TOOL], messages=doc_message(pdf, text))
    if model.startswith("claude-haiku"):
        kw["tool_choice"] = {"type": "tool", "name": "record_survey"}      # forced tool use works on Haiku
    else:                                  # Sonnet/Opus 5.5, Fable 5.1 reject forced tool_choice (400): ask in the prompt
        kw["tool_choice"] = {"type": "auto"}
        kw["messages"][0]["content"][1]["text"] += "\n\nRespond only by calling the record_survey tool; write no other text."
        if effort:
            kw["output_config"] = {"effort": effort}
    if temperature is not None:            # left out unless asked for: not every model accepts it
        kw["temperature"] = temperature
    return kw

def call(pdf, text):
    """One streamed API call. Returns (tool input dict, response, seconds). Streaming is required for max_tokens this large."""
    t0 = time.time()
    with client.messages.stream(**request_params(pdf, text, MODEL_ID, EFFORT, TEMPERATURE)) as s:
        r = s.get_final_message()
    block = next((b for b in r.content if b.type == "tool_use"), None)
    inp = block.input if block is not None else {}
    return inp, r, round(time.time() - t0, 1)

FULL_RETRY_NOTE = ("\n\nIMPORTANT: your previous attempt was malformed. Return the complete record_survey call with "
                   "one JSON object per section key (" + ", ".join(k for k in SCHEMA["properties"] if k not in META) +
                   "), each containing its fields as nested objects. Never write field names at the top level, never write "
                   "a section as a string, and never use <parameter> tags.")

def retry_text(rnd, form, miss):
    """Prompt for retry round `rnd`: re-ask only the sections that have missing fields. Returns (sections, text)."""
    secs = sorted({m[0] for m in miss}, key=lambda s: [x for x in SCHEMA["properties"]].index(s))
    return secs, (PROMPT + f"\n\nRETRY {rnd}: your earlier answer omitted some fields of this {form or ''} form. "
                  f"Return ONLY these top-level keys: {', '.join(secs)}. Include EVERY field inside each of them "
                  "(use null for blank or not-asked fields, with a confidence). Omit all other top-level keys. "
                  "Every section must be a JSON object, never a string.")

# ---------------- validation ----------------
def recover_strings(data):
    """Sections returned as strings: parse JSON strings back to objects; drop anything else (e.g. the
    '<parameter name=...>' garbage Sonnet sometimes writes) so the section counts as absent."""
    fixed, bad = [], []
    for k, v in list(data.items()):
        if isinstance(v, str) and k not in META:
            try:
                data[k] = json.loads(v) if v.lstrip().startswith("{") else None
                if data[k] is None: raise ValueError
                fixed.append(k)
            except (json.JSONDecodeError, ValueError):
                data.pop(k); bad.append(k)           # not recoverable: treat as absent
    return fixed, bad

def drop_extras(data):
    """A 'flattened' answer (seen on Sonnet) puts field names at the top level. Remove top-level keys the schema
    does not have and return how many there were; a large number means the answer is malformed."""
    extra = [k for k in data if k not in SCHEMA["properties"]]
    for k in extra:
        data.pop(k)
    return len(extra)

def is_malformed(data, n_extra, stop_reason="tool_use"):
    """A pass failed if the answer is too small or flattened, or the model did not finish with its tool call
    (stop_reason "max_tokens" = output cut off, possibly inside a value that still parses)."""
    return len(data) < MIN_TOP_KEYS or n_extra > MAX_EXTRA_KEYS or stop_reason != "tool_use"

def form_of(data):
    f = data.get("form_version")
    return f if isinstance(f, str) else (f.get("value") if isinstance(f, dict) else None)

def is_wrapped_val(path):
    d = SCHEMA
    for k in path:
        d = d["properties"][k]
    return is_wrapped(d)

def missing_leaves(data, form):
    """Paths of schema fields that the answer lacks (a bare null is accepted as a blank wrapped field)."""
    out = []
    for path, desc in LEAVES:
        if path[0] in META and len(path) == 1:
            ok, v = get(data, path)
            if not ok: out.append(path)
            continue
        if not applicable(path, form):
            continue
        ok, v = get(data, path)
        if not ok or (is_wrapped_val(path) and v is not None and not (isinstance(v, dict) and "value" in v)):
            out.append(path)
    return out

def fill_from(data, answer, miss, form):
    """Copy the leaves in `miss` from a retry `answer` into `data` (never overwriting). Returns how many were filled."""
    for path in miss:
        ok, v = get(answer, path)
        if ok:
            put(data, path, v)
    return len(miss) - len(missing_leaves(data, form))

def finalize(pdf, out_dir, model, effort, data, attempts, usage, form, temperature=None):
    """Write <out_dir>/<stem>.json = {model, effort, usage, attempts, report, data}; return (usage, attempts, report)."""
    pdf = Path(pdf)
    still = missing_leaves(data, form)
    try:
        pdf_check = page_check.sections_missing_pdf(str(pdf))
    except Exception as e:                      # unreadable PDF text layer etc.
        pdf_check = {"form": None, "pages": None, "missing": None, "error": str(e)[:120]}
    report = {"form": form, "pdf_check": pdf_check, "still_missing_count": len(still),
              "still_missing": ["/".join(m) for m in still][:200],
              "applicable_leaves": sum(1 for p, d in LEAVES if applicable(p, form))}
    out = Path(out_dir); out.mkdir(parents=True, exist_ok=True)
    # Written to a temp file and renamed: a run killed mid-write must not leave a truncated .json that a
    # re-run would count as done (04_run_extraction.py skips PDFs whose .json exists)
    target = out / (pdf.stem + ".json")
    tmp = target.with_suffix(".tmp")
    tmp.write_text(json.dumps(
        {"model": model, "effort": effort, "temperature": temperature, "usage": usage, "attempts": attempts,
         "report": report, "data": data}, indent=1))
    tmp.replace(target)
    return usage, attempts, report

def extract(pdf, out_dir, model=None, effort=None, temperature=None):
    """Run the full validate-and-retry extraction for one PDF and write <out_dir>/<stem>.json."""
    global MODEL_ID, EFFORT, TEMPERATURE
    MODEL_ID, EFFORT, TEMPERATURE = model or config.DEFAULT_MODEL, effort, temperature
    pdf = Path(pdf)
    Path(out_dir).mkdir(parents=True, exist_ok=True)      # fail before spending money, not after
    attempts, usage = [], {"input_tokens": 0, "cache_read_input_tokens": 0, "cache_creation_input_tokens": 0, "output_tokens": 0}
    def log(kind, r, secs, note=""):
        u = r.usage
        for k in usage: usage[k] += getattr(u, k, 0) or 0
        # `model_returned` records the exact model the API answered with (the ids in config may be aliases)
        attempts.append({"kind": kind, "stop_reason": r.stop_reason, "model_returned": getattr(r, "model", None),
                         "secs": secs, "note": note,
                         **{k: getattr(u, k, 0) or 0 for k in usage}})

    def attempt(text, kind):
        d, r, secs = call(pdf, text)
        d = dict(d)
        fixed, bad = recover_strings(d)
        n_extra = drop_extras(d)
        log(kind, r, secs, f"top_keys={len(d)} extra_keys_dropped={n_extra} recovered_strings={fixed} unparseable={bad}")
        return d, n_extra, r.stop_reason

    data, n_extra, stop = attempt(PROMPT, "pass1")
    # malformed answer (too few sections, or field names flattened to the top level): repeat the whole request, at most twice
    for i in range(1, MAX_FULL_RETRIES + 1):
        if not is_malformed(data, n_extra, stop):
            break
        d2, e2, stop2 = attempt(PROMPT + FULL_RETRY_NOTE, f"full_retry{i if i > 1 else ''}")
        # a finished answer beats a cut-off one; otherwise the one with more sections and fewer extras
        if (stop2 == "tool_use", len(d2), -e2) > (stop == "tool_use", len(data), -n_extra):
            data, n_extra, stop = d2, e2, stop2

    form = form_of(data)
    for rnd in range(1, MAX_RETRIES + 1):
        miss = missing_leaves(data, form)
        if not miss:
            break
        secs_needed, txt = retry_text(rnd, form, miss)
        d3, r3, s3 = call(pdf, txt)
        d3 = dict(d3); recover_strings(d3)
        filled = fill_from(data, d3, miss, form)
        log(f"retry{rnd}", r3, s3, f"asked={secs_needed} filled={filled}/{len(miss)}"
            + ("" if r3.stop_reason == "tool_use" else f" NOT_FINISHED({r3.stop_reason})"))
        if form is None:
            form = form_of(data)
        if filled == 0:
            break           # model keeps omitting (usually a genuinely blank field): don't pay for round 2
    return finalize(pdf, out_dir, MODEL_ID, EFFORT, data, attempts, usage, form, TEMPERATURE)

if __name__ == "__main__":      # ad-hoc use: python -m bcs.extract <out_dir> <pdf> [--model M] [--effort low]
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("out_dir"); ap.add_argument("pdfs", nargs="+")
    ap.add_argument("--model", default=config.DEFAULT_MODEL); ap.add_argument("--effort", default=None,
                    choices=["low", "medium", "high", "xhigh", "max"])
    a = ap.parse_args()
    for p in a.pdfs:
        u, at, rep = extract(p, a.out_dir, a.model, a.effort)
        print(f"{Path(p).name}: attempts={[x['kind'] for x in at]} out={u['output_tokens']:,} "
              f"in={u['input_tokens']:,} cache_read={u['cache_read_input_tokens']:,} "
              f"still_missing={rep['still_missing_count']}/{rep['applicable_leaves']}", flush=True)
        for x in at: print("   ", x["kind"], x["stop_reason"], f"{x['secs']}s", x["note"][:160], flush=True)
