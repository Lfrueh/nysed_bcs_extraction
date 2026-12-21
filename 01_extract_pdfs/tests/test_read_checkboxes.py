"""
Tests for the checkbox reader (09_read_checkboxes.py): ticked(), read_pdf() and its problem reporting.

    .venv/bin/python tests/test_read_checkboxes.py         # plain run, no pytest needed
    .venv/bin/python -m pytest tests/test_read_checkboxes.py   # if pytest is installed

Free: no API, and no survey data needed for the synthetic cases. The two real-PDF checks are skipped when the
sample PDFs are not on this machine. Why this matters: the reader outranks both models in the merge, so a
box it reads as empty overrides a correct model answer.

The synthetic forms mimic what the real 2005 PDFs do: a checkbox widget gives the box's position (its own value is
always empty) and a ticked box is a stroked drawing of two path items inside the widget's rectangle; an empty box is
a filled shape.
"""
import importlib.util, sys, tempfile
from pathlib import Path

import fitz

ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(ROOT))
from bcs import config

spec = importlib.util.spec_from_file_location("read_checkboxes", ROOT / "09_read_checkboxes.py")
rc = importlib.util.module_from_spec(spec)
spec.loader.exec_module(rc)

BOX = 9


def add_box(page, name, x, y):
    w = fitz.Widget()
    w.field_type = fitz.PDF_WIDGET_TYPE_CHECKBOX
    w.field_name = name
    w.rect = fitz.Rect(x, y, x + BOX, y + BOX)
    page.add_widget(w)


def draw_tick(page, x, y):
    sh = page.new_shape()                                   # two line segments = one stroked path of 2 items
    sh.draw_polyline([(x + 1, y + 5), (x + 4, y + 8), (x + 8, y + 1)])
    sh.finish(width=1, closePath=False)
    sh.commit()


def draw_empty(page, x, y):
    sh = page.new_shape()                                   # filled shape, as an empty box is on the real forms
    sh.draw_rect(fitz.Rect(x, y, x + BOX, y + BOX))
    sh.finish(fill=(1, 1, 1), color=None)
    sh.commit()


def widgets_ticked(page):
    drawings = [d for d in page.get_drawings() if d["type"] == "s" and len(d["items"]) == 2]
    return {w.field_name: rc.ticked(drawings, w) for w in page.widgets()}


def test_ticked_box_is_read_as_ticked():
    page = fitz.open().new_page()
    add_box(page, "ticked", 100, 100)
    draw_tick(page, 100, 100)
    assert widgets_ticked(page) == {"ticked": True}


def test_empty_box_is_not_ticked():
    page = fitz.open().new_page()
    add_box(page, "empty", 100, 100)
    draw_empty(page, 100, 100)
    assert widgets_ticked(page) == {"empty": False}


def test_mark_outside_the_box_does_not_count():
    page = fitz.open().new_page()
    add_box(page, "elsewhere", 100, 100)
    draw_tick(page, 300, 300)                               # a tick near a different box
    assert widgets_ticked(page) == {"elsewhere": False}


def test_each_box_is_judged_on_its_own_mark():
    page = fitz.open().new_page()
    add_box(page, "a", 100, 100)
    add_box(page, "b", 100, 150)
    draw_tick(page, 100, 100)
    draw_empty(page, 100, 150)
    assert widgets_ticked(page) == {"a": True, "b": False}


def test_known_limit_tick_drawn_with_another_shape_reads_as_empty():
    # Documents the rule rather than endorsing it: only two-item strokes count, so a tick drawn as three
    # segments reads as empty. This is why 10b flags cells where the reader and the models disagree.
    page = fitz.open().new_page()
    add_box(page, "three_part_tick", 100, 100)
    sh = page.new_shape()
    sh.draw_polyline([(101, 105), (103, 107), (104, 108), (108, 101)])
    sh.finish(width=1, closePath=False)
    sh.commit()
    assert widgets_ticked(page) == {"three_part_tick": False}


def test_pdf_without_widgets_reports_no_groups_found():
    with tempfile.TemporaryDirectory() as tmp:
        doc = fitz.open()
        doc.new_page().insert_text((72, 72), "Part 1 of 6")  # a form page with no checkbox widgets (e.g. a scan)
        doc.save(Path(tmp) / "scan.pdf")
        old = config.PDF_DIRS["2005"]
        config.PDF_DIRS["2005"] = Path(tmp)
        try:
            year, name, out, n_found, problems = rc.read_pdf(("2005", "scan.pdf"))
        finally:
            config.PDF_DIRS["2005"] = old
    assert out == {} and n_found == 0                      # not found = NA, never "none ticked"
    assert "no checkbox groups found" in problems


def test_unreadable_pdf_is_reported():
    with tempfile.TemporaryDirectory() as tmp:
        (Path(tmp) / "bad.pdf").write_text("not a pdf")
        old = config.PDF_DIRS["2005"]
        config.PDF_DIRS["2005"] = Path(tmp)
        try:
            year, name, out, n_found, problems = rc.read_pdf(("2005", "bad.pdf"))
        finally:
            config.PDF_DIRS["2005"] = old
    assert out == {} and n_found == 0
    assert problems and problems[0].startswith("unreadable")


def _real(name, year="2005"):
    return config.PDF_DIRS[year] / name


def test_real_pdfs_ticked_and_unticked_instructional_use():
    ticked_pdf, empty_pdf = "Arlington CSD Building 0008.pdf", "Clarkstown CSD Building 0006.pdf"
    if not (_real(ticked_pdf).exists() and _real(empty_pdf).exists()):
        print("skipped: sample PDFs not on this machine")
        return
    key = "occupancy_and_use.use_instructional"
    assert rc.read_pdf(("2005", ticked_pdf))[2][key] == "Y"
    assert rc.read_pdf(("2005", empty_pdf))[2][key] == "N"


if __name__ == "__main__":
    tests = [(n, f) for n, f in sorted(globals().items()) if n.startswith("test_") and callable(f)]
    for n, f in tests:
        f()
        print("ok  ", n)
    print(f"{len(tests)} tests passed")
