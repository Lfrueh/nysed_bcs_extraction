"""
Free test of the Batch API runner (bcs/batch.py): the batches client is replaced by an in-memory fake, so nothing is
sent and nothing is spent.    .venv/bin/python tests/test_batch_mock.py

Checks: stages (pass1 -> retry1 for a PDF whose first answer lacks a section, straight to done for a complete one),
resume from the state file, request contents (only the missing sections are re-asked), output file format, batch cost.
"""
import copy, json, shutil, sys, tempfile
from pathlib import Path
from types import SimpleNamespace
sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
sys.path.insert(0, str(Path(__file__).resolve().parent))
import test_extract_mock as T          # reuses full_answer(); runs its own mock checks on import
from bcs import config, extract, batch

tmp = Path(tempfile.mkdtemp())
config.RUNS_DIR = tmp / "runs"; batch.config.RUNS_DIR = config.RUNS_DIR; batch.STATE_DIR = config.RUNS_DIR / "batches"
rows = [{"year": "2005", "file_name": "Arlington CSD Building 0008.pdf"}, {"year": "2005", "file_name": "Corning City SD Building 0010.pdf"}]
ok = T.full_answer("2005"); partial = copy.deepcopy(ok); partial.pop("hvac")
sent, store = [], {}

class FakeBatches:
    def create(self, requests):
        bid = f"msgbatch_{len(sent)}"; sent.append([(r["custom_id"], r["params"]["messages"][0]["content"][1]["text"]) for r in requests])
        store[bid] = requests; return SimpleNamespace(id=bid)
    def retrieve(self, bid): return SimpleNamespace(processing_status="ended")
    def results(self, bid):
        for r in store[bid]:
            iid, stage = r["custom_id"].rsplit("-", 1); text = r["params"]["messages"][0]["content"][1]["text"]
            if stage == "pass1": ans = partial if iid == "i00000" else ok            # first PDF lacks hvac
            else: ans = {"hvac": ok["hvac"]}                                         # retry answer
            u = SimpleNamespace(input_tokens=10, cache_read_input_tokens=0, cache_creation_input_tokens=0, output_tokens=100)
            msg = SimpleNamespace(usage=u, stop_reason="tool_use", content=[SimpleNamespace(type="tool_use", input=copy.deepcopy(ans))])
            yield SimpleNamespace(custom_id=r["custom_id"], result=SimpleNamespace(type="succeeded", message=msg))

extract.client = SimpleNamespace(messages=SimpleNamespace(batches=FakeBatches()))
done = []
res = batch.run("haiku", rows, "test", on_done=lambda it, usage, att, rep: done.append((it["file_name"], len(att), rep["still_missing_count"])), poll=0, log=lambda *a: None)
assert res == {"pdfs": 2, "complete": 2}, res
assert len(sent) == 2 and len(sent[0]) == 2 and len(sent[1]) == 1, [len(s) for s in sent]      # batch 1: both PDFs; batch 2: retry of PDF 1
assert "RETRY 1" in sent[1][0][1] and "hvac" in sent[1][0][1] and "identification" not in sent[1][0][1].split("Return ONLY")[1]
a = json.loads((config.RUNS_DIR / "claude-haiku-5-5" / "2005" / "Arlington CSD Building 0008.json").read_text())
assert [x["kind"] for x in a["attempts"]] == ["batch_pass1", "batch_retry1"] and all(x["batch"] for x in a["attempts"])
assert a["report"]["still_missing_count"] == 0 and a["usage"]["output_tokens"] == 200
b = json.loads((config.RUNS_DIR / "claude-haiku-5-5" / "2005" / "Corning City SD Building 0010.json").read_text())
assert [x["kind"] for x in b["attempts"]] == ["batch_pass1"]
# a second run finds everything done and sends nothing
n = len(sent); batch.run("haiku", rows, "test", poll=0, log=lambda *a: None); assert len(sent) == n
# batch price is half
sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
import importlib.util
spec = importlib.util.spec_from_file_location("run04", Path(__file__).resolve().parent.parent / "04_run_extraction.py"); m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m)
full = (10 * 0.10 + 100 * 0.50) / 1e6
assert abs(m.attempts_cost("claude-haiku-5-5", a["attempts"]) - 2 * full * 0.5) < 1e-12
shutil.rmtree(tmp)
print("batch mock checks passed (no API calls were made)")
