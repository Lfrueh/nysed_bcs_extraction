"""
STEP 09 - Read the checkbox fields straight from the PDF drawings (free: no model, no API).

    .venv/bin/python 09_read_checkboxes.py                       # every PDF in config/all_pdfs.csv
    .venv/bin/python 09_read_checkboxes.py --list config/validation_sample.csv

The survey PDFs have real checkbox widgets (their positions are in the PDF) and a ticked box is a drawn mark
(a stroked shape of two path items) inside the widget's rectangle; an empty box has a different (filled) shape.
That makes checkboxes exactly readable in code, which a vision model gets wrong more often than other fields
(grades housed, heat source). Fields read this way:
    both years  building uses (4 boxes, Y/N) and non-instructional spaces used for instruction (list)
    2005 only   grades housed (list), HVAC technology (list), heat generation source (list)
The 2010 form prints grades, technology and heat source as text, so those stay with the model.
Values use the labels as printed on the form (2005: "Constant Volume (CV)", "Furnace-Forced Air" ...).
A group is NA (not "none ticked") when its widgets are not found, e.g. the page is missing.

Writes runs/tables/pdf_marks_long.csv in the same layout as the model tables (step 06), so it can be scored against
the hand extraction (07_score_handextraction.R pdf_marks) and merged (10a_merge_sources.R).
"""
import argparse, csv, re, sys
from multiprocessing import Pool
from pathlib import Path

import fitz

sys.path.insert(0, str(Path(__file__).resolve().parent))
from bcs import config

USES = [("a ", "use_instructional"), ("b ", "use_district_admin"), ("c ", "use_other_district"), ("d ", "use_other_org")]
NONINSTR = {"Cafeteria": "Cafeteria", "Gymnasium": "Gymnasium", "Administrative Space": "Administrative Space", "Library": "Library",
            "Lobby": "Lobby", "Stairwell": "Stairwell", "Storage": "Storage", "Storage Space": "Storage",
            "Other Describe here": "Other", "Other": "Other"}
GRADES_ROW1 = ["PreK", "K", "1", "2", "3", "4", "5", "6", "7", "8"]          # 'Grades Housed' widgets, left to right
GRADES_OTHER = {"9": "9", "10": "10", "11": "11", "12": "12", "Ungraded": "Ungraded", "other": "Other"}
TECH = {"Constant Volume CV": "Constant Volume (CV)", "Variable Air Volume VAV": "Variable Air Volume (VAV)",
        "DualDuct or MultiZon": "Dual-Duct or Multi-Zon"}
SOURCE = {"Boiler  Hot Water": "Boiler - Hot Water", "Boiler  Steam": "Boiler - Steam", "FurnaceForced Air": "Furnace-Forced Air"}


def ticked(page_drawings, w):
    return any(fitz.Rect(x["rect"]).intersects(w.rect) for x in page_drawings)


FORM_TEXT = {"2005": "Part 1 of 6", "2010": "BCS 2010-11"}      # printed on the form's first page


def read_pdf(args):
    year, name = args
    out = {}                                           # path -> value (None = not found)
    problems = []                                      # reported per PDF, so nothing fails silently
    try:
        doc = fitz.open(config.PDF_DIRS[year] / name)
    except Exception as e:
        return year, name, out, 0, [f"unreadable: {type(e).__name__}"]
    n_found = 0
    # collect widgets and ticked marks per page; a page that fails is empty and reported, never "all unticked"
    pages = []
    for i, pg in enumerate(doc):
        try:
            dr = [x for x in pg.get_drawings() if x["type"] == "s" and len(x["items"]) == 2]
            pages.append([(w.field_name, w.rect, ticked(dr, w)) for w in (pg.widgets() or [])])
        except Exception as e:
            pages.append([]); problems.append(f"page {i + 1} failed: {type(e).__name__}")
    # Page 1 is assumed to be the first form page (uses, grades). Only reported: a cover page would show here
    if len(doc) and FORM_TEXT[year] not in doc[0].get_text():
        problems.append("page 1 lacks the expected form text")
    allw = [(i, n, r, t) for i, p in enumerate(pages) for n, r, t in p]
    first = pages[0] if pages else []
    # building uses and non-instructional spaces: page 1, both years
    for prefix, key in USES:
        w = [t for n, r, t in first if re.match(rf"^{prefix.strip()}\s+Used", n)]
        if w:
            out[f"occupancy_and_use.{key}"] = "Y" if w[0] else "N"; n_found += 1
    ni = [(NONINSTR[n], t) for n, r, t in first if n in NONINSTR]
    if len(ni) == 8:
        out["occupancy_and_use.noninstructional_spaces_used"] = "; ".join(l for l, t in ni if t); n_found += 1
    if year == "2005":
        gh = sorted([(r.x0, t) for n, r, t in first if n == "Grades Housed"])
        other = [(GRADES_OTHER[n], t) for n, r, t in first if n in GRADES_OTHER]
        if len(gh) == 10 and len(other) == 6:
            got = [l for l, (x, t) in zip(GRADES_ROW1, gh) if t] + [l for l, t in other if t]
            out["occupancy_and_use.grades_housed"] = "; ".join(got); n_found += 1
        tech = [(TECH[n], t) for i, n, r, t in allw if n in TECH]
        src = [(SOURCE[n], t) for i, n, r, t in allw if n in SOURCE]
        cv = [(i, r) for i, n, r, t in allw if n == "Constant Volume CV"]
        bo = [(i, r) for i, n, r, t in allw if n == "Boiler  Hot Water"]
        oth = [(i, r, t) for i, n, r, t in allw if n.startswith("Other_")]      # the 'Other' boxes: same page, same row
        if len(tech) == 3 and cv:                     # 'Other' sits in the second column of the technology block
            o = [t for i, r, t in oth if i == cv[0][0] and abs(r.y0 - cv[0][1].y0) < 25 and abs(r.x0 - cv[0][1].x0) > 50]
            if len(o) == 1:
                out["hvac.technology"] = "; ".join([l for l, t in tech if t] + (["Other"] if o[0] else [])); n_found += 1
        if len(src) == 3 and bo:
            o = [t for i, r, t in oth if i == bo[0][0] and abs(r.y0 - bo[0][1].y0) < 3]
            if len(o) == 1:
                out["hvac.heat_generation.source"] = "; ".join([l for l, t in src if t] + (["Other"] if o[0] else [])); n_found += 1
    if n_found == 0 and not problems:
        problems.append("no checkbox groups found")
    return year, name, out, n_found, problems


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--list", default=str(config.ROOT / "config" / "all_pdfs.csv"))
    ap.add_argument("--workers", type=int, default=6)
    a = ap.parse_args()
    rows = list(csv.DictReader(open(a.list)))
    kinds = {r["path"]: r["kind"] for r in csv.DictReader(open(config.FIELD_LIST))}
    PATHS = {"2005": ["occupancy_and_use." + k for _, k in USES] + ["occupancy_and_use.noninstructional_spaces_used", "occupancy_and_use.grades_housed",
                                                                   "hvac.technology", "hvac.heat_generation.source"],
             "2010": ["occupancy_and_use." + k for _, k in USES] + ["occupancy_and_use.noninstructional_spaces_used"]}
    header = ["model", "year", "file_name", "path", "kind", "asked", "value_raw", "confidence", "value_clean", "is_list", "flag_key_missing",
              "flag_not_asked_but_filled", "flag_off_list", "flag_review_M", "flag_review_L", "flag_page_missing", "form_detected", "sections_missing_pdf"]
    out_path = config.RUNS_DIR / "tables" / "pdf_marks_long.csv"
    out_path.parent.mkdir(parents=True, exist_ok=True)
    with Pool(a.workers) as pool, open(out_path, "w", newline="") as f:
        w = csv.writer(f); w.writerow(header); n = 0; nofound = 0; problem_rows = []
        for year, name, got, nf, problems in pool.imap(read_pdf, [(r["year"], r["file_name"]) for r in rows], chunksize=20):
            n += 1; nofound += nf == 0
            problem_rows += [[year, name, nf, p] for p in problems]
            for p in PATHS[year]:
                v = got.get(p)
                w.writerow(["pdf_marks", year, name, p, kinds[p], "TRUE", "" if v is None else v, "", "" if v is None else v,
                            "TRUE" if kinds[p] == "checkbox_list" else "FALSE", "TRUE" if v is None else "FALSE",
                            "FALSE", "FALSE", "FALSE", "FALSE", "FALSE", year, ""])      # key_missing = checkbox group not found in the PDF
            if n % 1000 == 0:
                print(f"{n} PDFs read", flush=True)
    prob_path = config.RUNS_DIR / "tables" / "pdf_marks_problems.csv"
    with open(prob_path, "w", newline="") as f:
        pw = csv.writer(f); pw.writerow(["year", "file_name", "groups_found", "problem"]); pw.writerows(problem_rows)
    print(f"done: {n} PDFs, {nofound} with no checkbox widgets found -> {out_path}")
    print(f"{len(problem_rows)} problems on {len({(r[0], r[1]) for r in problem_rows})} PDFs listed in {prob_path}")


if __name__ == "__main__":
    main()
