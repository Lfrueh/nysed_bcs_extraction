"""
Free test of the validate-and-retry layer in bcs/extract.py: the API call is replaced by canned answers,
so nothing is sent and nothing is spent.

    .venv/bin/python tests/test_extract_mock.py

Cases: (1) complete answer -> no retry; (2) one section missing -> one retry fills it, existing values are kept;
(3) a section returned as a JSON string -> recovered; (4) empty answer -> whole request repeated;
(5) the other year's fields are absent -> not treated as missing; (6) output file and cost bookkeeping.
"""
import copy, json, sys, tempfile
from pathlib import Path
from types import SimpleNamespace
sys.path.insert(0, str(Path(__file__).resolve().parent.parent))
from bcs import config, extract
from bcs.schema_util import SCHEMA, META, is_wrapped, leaf_paths, applicable

PDF = config.PDF_DIRS["2005"] / "Arlington CSD Building 0008.pdf"

def fake_response(inp):
    u = SimpleNamespace(input_tokens=10, cache_read_input_tokens=0, cache_creation_input_tokens=0, output_tokens=100)
    return SimpleNamespace(usage=u, stop_reason="tool_use", content=[SimpleNamespace(type="tool_use", input=inp)])

def full_answer(form):
    """A schema-complete answer for `form`; every wrapped leaf is {"value": None, "confidence": "H"}."""
    data = {"form_version": form, "extraction_notes": None}
    for path, desc in leaf_paths():
        if path[0] in META or not applicable(path, form):
            continue
        d = data
        for k in path[:-1]: d = d.setdefault(k, {})
        node = SCHEMA
        for k in path: node = node["properties"][k]
        d[path[-1]] = {"value": None, "confidence": "H"} if is_wrapped(node) else None
    return data

def run(answers, form="2005"):
    """Run extract() with the given list of canned answers (one per API call)."""
    calls = []
    def fake_call(pdf, text):
        calls.append(text)
        return copy.deepcopy(answers[min(len(calls) - 1, len(answers) - 1)]), fake_response({}), 0.0
    extract.call = fake_call
    with tempfile.TemporaryDirectory() as tmp:
        usage, attempts, report = extract.extract(PDF, tmp, "claude-haiku-5-5")
        saved = json.loads(next(Path(tmp).glob("*.json")).read_text())
    return calls, attempts, report, saved

ok = full_answer("2005")

# (1) complete answer
calls, attempts, report, saved = run([ok])
assert len(calls) == 1 and report["still_missing_count"] == 0 and report["form"] == "2005", report
assert saved["data"]["form_version"] == "2005" and saved["usage"]["output_tokens"] == 100

# (2) one section missing: retry asks only for it, existing values are not overwritten
partial = copy.deepcopy(ok); partial.pop("hvac"); partial["identification"]["city"] = {"value": "KEEP", "confidence": "H"}
retry_answer = {"hvac": ok["hvac"], "identification": {"city": {"value": "OVERWRITE", "confidence": "L"}}}
calls, attempts, report, saved = run([partial, retry_answer])
assert len(calls) == 2 and "hvac" in calls[1] and report["still_missing_count"] == 0, (len(calls), report)
assert saved["data"]["identification"]["city"]["value"] == "KEEP"

# (3) a section returned as a JSON string is recovered
stringy = copy.deepcopy(ok); stringy["hvac"] = json.dumps(ok["hvac"])
calls, attempts, report, saved = run([stringy])
assert len(calls) == 1 and isinstance(saved["data"]["hvac"], dict) and report["still_missing_count"] == 0

# (4) an empty answer repeats the whole request once
calls, attempts, report, saved = run([{}, ok])
assert [a["kind"] for a in attempts] == ["pass1", "full_retry"] and report["still_missing_count"] == 0

# (4b) a flattened answer (field names at the top level, sections as junk strings) is repeated and then accepted
flat = {"form_version": "2005", "extraction_notes": None, "identification": "\n<parameter name=\"district_name\">x", "city": {"value": "x", "confidence": "H"},
        "street": {"value": "x", "confidence": "H"}, "zip": {"value": "x", "confidence": "H"}, "gsf": {"value": "1", "confidence": "H"}}
calls, attempts, report, saved = run([flat, ok])
assert [a["kind"] for a in attempts] == ["pass1", "full_retry"] and report["still_missing_count"] == 0, [a["kind"] for a in attempts]
assert "city" not in saved["data"] and isinstance(saved["data"]["identification"], dict)
# (4c) still malformed after two repeats: stops (never loops) and reports the missing fields
calls, attempts, report, saved = run([flat])
assert len(calls) <= 3 + 2 and report["still_missing_count"] > 0

# (5) fields of the other form year are not required: a 2010 answer lacks the 2005-only fields
f2010 = full_answer("2010")
assert "mold_classrooms" not in f2010["indoor_air_quality"] and "firm_address" in f2010["architect_engineer"]
calls, attempts, report, saved = run([f2010], form="2010")
assert len(calls) == 1 and report["still_missing_count"] == 0 and report["form"] == "2010", report

# (6) bookkeeping: cost of a Haiku run from the logged usage
cost = sum(config.request_cost("claude-haiku-5-5", a) for a in attempts)
assert abs(cost - (10 * 0.10 + 100 * 0.50) / 1e6) < 1e-12
print("all mock checks passed (no API calls were made)")
