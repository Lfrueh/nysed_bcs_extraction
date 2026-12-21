"""
Run the extraction through the Message Batches API (half price; results usually within an hour, at most 24 h).

    from bcs import batch
    batch.run(model_key, rows, tag, effort=None, on_done=callback)

The same validate-and-retry logic as bcs/extract.py, but each stage is one batch of requests for ALL PDFs that
need that stage:
    pass1        full extraction of every PDF
    full_retryN  repeat of the whole request for PDFs whose answer was malformed (flattened / too few sections)
    retryN       re-ask of only the sections with missing fields
A PDF moves to the next stage when its batch ends and is written to runs/<model>/<year>/<stem>.json (same format as
extract.py, with `batch: true` on every attempt) when it is complete. Prompt caching is not used (batch requests are
processed independently), so each request pays for its PDF at the batch rate; usage x 0.5 is the logged cost.

Resumable: progress (batch ids, stage of every PDF) is kept in runs/batches/state_<model>_<tag>.json and the
partial answers in runs/batches/partial/. If the script is stopped, run the same command again and it picks up the
batches that are still processing at Anthropic. Batches are split into chunks of CHUNK requests (size limit 256 MB).
"""
import json, time
from pathlib import Path

from bcs import config, extract

CHUNK = 500
STATE_DIR = config.RUNS_DIR / "batches"
USAGE_KEYS = ("input_tokens", "cache_read_input_tokens", "cache_creation_input_tokens", "output_tokens")
FAIL_LIMIT = 3                 # a request that errors/expires this many times is finished with what we have


def _load(path, default):
    return json.loads(path.read_text()) if path.exists() else default


def _save(path, obj):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(".tmp"); tmp.write_text(json.dumps(obj)); tmp.replace(path)


def run(model_key, rows, tag, effort=None, on_done=None, poll=60, log=print, temperature=None):
    model = config.MODELS[model_key]
    sp = STATE_DIR / f"state_{model}_{tag}.json"
    partial = STATE_DIR / "partial" / f"{model}_{tag}"
    state = _load(sp, None)
    if state is None:                                           # first run: one item per PDF still to do
        state = {"items": {}, "batches": []}
        for i, r in enumerate(rows):
            out = config.RUNS_DIR / model / r["year"] / (Path(r["file_name"]).stem + ".json")
            if not out.exists():
                state["items"][f"i{i:05d}"] = {"year": r["year"], "file_name": r["file_name"], "stage": "pass1", "attempts": [],
                                               "usage": dict.fromkeys(USAGE_KEYS, 0), "fails": 0, "n_extra": 0}
        _save(sp, state)
    items = state["items"]
    client = extract.client

    def data_of(iid):
        return _load(partial / f"{iid}.json", {})

    def pdf_of(it):
        return config.PDF_DIRS[it["year"]] / it["file_name"]

    def text_for(iid, it):
        stage = it["stage"]
        if stage == "pass1":
            return extract.PROMPT
        if stage.startswith("full_retry"):
            return extract.PROMPT + extract.FULL_RETRY_NOTE
        data = data_of(iid); form = extract.form_of(data)
        return extract.retry_text(int(stage[5:]), form, extract.missing_leaves(data, form))[1]

    def finish(iid, it):
        data = data_of(iid)
        usage, attempts, report = extract.finalize(pdf_of(it), config.RUNS_DIR / model / it["year"], model, effort,
                                                   data, it["attempts"], it["usage"], extract.form_of(data), temperature)
        it["stage"] = "done"
        (partial / f"{iid}.json").unlink(missing_ok=True)
        if on_done:
            on_done(it, usage, it["attempts"], report)

    def advance(iid, it, answer):
        """Process the answer for the item's current stage and move it to its next stage (or finish it)."""
        stage = it["stage"]
        d = dict(answer)
        fixed, bad = extract.recover_strings(d)
        n_extra = extract.drop_extras(d) if not stage.startswith("retry") else 0
        data = data_of(iid)
        if stage == "pass1":
            data, it["n_extra"] = d, n_extra
        elif stage.startswith("full_retry"):
            if (len(d), -n_extra) > (len(data), -it["n_extra"]):
                data, it["n_extra"] = d, n_extra
        if stage == "pass1" or stage.startswith("full_retry"):
            n = 0 if stage == "pass1" else (1 if stage == "full_retry1" else int(stage[10:]))
            stop = it["attempts"][-1].get("stop_reason", "tool_use")     # same truncation rule as extract.py
            if extract.is_malformed(data, it["n_extra"], stop) and n < extract.MAX_FULL_RETRIES:
                it["stage"] = f"full_retry{n + 1}"
            else:
                form = extract.form_of(data)
                it["stage"] = "retry1" if extract.missing_leaves(data, form) and extract.MAX_RETRIES > 0 else "done"
        else:                                                    # retryN
            rnd = int(stage[5:]); form = extract.form_of(data)
            miss = extract.missing_leaves(data, form)
            filled = extract.fill_from(data, d, miss, form)
            it["attempts"][-1]["note"] += f" filled={filled}/{len(miss)}"
            still = extract.missing_leaves(data, extract.form_of(data))
            it["stage"] = "done" if (filled == 0 or rnd >= extract.MAX_RETRIES or not still) else f"retry{rnd + 1}"
        _save(partial / f"{iid}.json", data)
        if it["stage"] == "done":
            finish(iid, it)

    def handle(res):
        iid, stage = res.custom_id.rsplit("-", 1)
        it = items.get(iid)
        if it is None or it["stage"] != stage:                  # stale result of a stage already handled
            return
        r = res.result
        if r.type != "succeeded":
            it["fails"] += 1
            it["attempts"].append({"kind": f"batch_{stage}_{r.type}", "batch": True, "stop_reason": r.type, "secs": 0,
                                   "note": str(getattr(r, "error", ""))[:120], **dict.fromkeys(USAGE_KEYS, 0)})
            if it["fails"] >= FAIL_LIMIT:
                it["stage"] = "done"; finish(iid, it)
            return
        msg = r.message
        use = {k: getattr(msg.usage, k, 0) or 0 for k in USAGE_KEYS}
        for k in USAGE_KEYS: it["usage"][k] += use[k]
        block = next((b for b in msg.content if b.type == "tool_use"), None)
        it["attempts"].append({"kind": f"batch_{stage}", "batch": True, "stop_reason": msg.stop_reason, "secs": 0,
                               "model_returned": getattr(msg, "model", None), "note": f"top_keys={len(block.input) if block else 0}", **use})
        advance(iid, it, block.input if block is not None else {})

    while True:
        inflight = {iid for b in state["batches"] if not b.get("processed") for iid in b["ids"]}
        pending = [iid for iid, it in items.items() if it["stage"] != "done" and iid not in inflight]
        for k in range(0, len(pending), CHUNK):                  # submit everything that is waiting for a stage
            ids = pending[k:k + CHUNK]
            reqs = [{"custom_id": f"{iid}-{items[iid]['stage']}",
                     "params": extract.request_params(pdf_of(items[iid]), text_for(iid, items[iid]), model, effort, temperature)} for iid in ids]
            b = client.messages.batches.create(requests=reqs)
            state["batches"].append({"id": b.id, "ids": ids, "stage": items[ids[0]]["stage"], "processed": False})
            log(f"submitted batch {b.id}: {len(ids)} requests (stage {items[ids[0]]['stage']})")
            _save(sp, state)
        open_b = [b for b in state["batches"] if not b.get("processed")]
        if not open_b:
            break
        for b in open_b:
            while client.messages.batches.retrieve(b["id"]).processing_status != "ended":
                log(f"waiting for batch {b['id']} ...")
                time.sleep(poll)
            for res in client.messages.batches.results(b["id"]):
                handle(res)
            b["processed"] = True
            _save(sp, state)
            left = sum(1 for it in items.values() if it["stage"] != "done")
            log(f"batch {b['id']} processed; {len(items) - left} of {len(items)} PDFs complete")
    return {"pdfs": len(items), "complete": sum(1 for it in items.values() if it["stage"] == "done")}
