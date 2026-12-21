"""
Deterministic missing-page check from the PDF text layer (does not rely on the model).

    sections_missing_pdf(pdf) -> {"form": "2005"|"2010"|None, "pages": n, "missing": [section, ...]}

2005 form: sections live on "Part N of 6" pages. 2010 form: each section has numbered-question headings.
A section is reported missing when any of its markers is absent from the text. If the PDF has no text
layer at all the result is {"missing": None} (unknown).
"""
import re

import fitz

# 2005: which "Part N of 6" pages hold each section of the focused schema
PART2005 = {"identification": [1], "occupancy_and_use": [1], "ratings": [1], "architect_engineer": [1],
            "moisture_envelope": [2, 3], "hvac": [5], "environment": [6], "indoor_air_quality": [6]}
MARK2010 = {
    "identification": ["1 Name of School District", "2 BEDS District Code"],
    "occupancy_and_use": ["16 For which of the following", "17 How many students", "23 Number of Instructional"],
    "ratings": ["105 a Rating of Space", "107 Overall building rating"],
    "architect_engineer": ["109 A_E Firm Name", "113 A_E Name"],
    "moisture_envelope": ["44 Foundation", "61 Exterior Walls", "67 Windows", "68 Roof", "69 Skylights"],
    "interior_floors": ["56 Carpet"],
    "hvac": ["74 HVAC Systems Type", "75 Heat Generating", "81 HVAC Control"],
    "environment": ["90 General Appearance", "91 Cleanliness", "95 Evidence of Vermin"],
    "indoor_air_quality": ["97 Mold", "99 Ventilation", "100 Indoor air quality"],
}
norm = lambda s: re.sub(r"\s+", " ", s)


def sections_missing_pdf(pdf):
    d = fitz.open(pdf)
    text = norm("\n".join(p.get_text() for p in d))
    if len(text.strip()) < 200:
        return {"form": None, "pages": len(d), "missing": None}
    if "BCS 2010-11" in text:
        miss = [s for s, ms in MARK2010.items() if not all(norm(m) in text for m in ms)]
        return {"form": "2010", "pages": len(d), "missing": miss}
    parts = {int(n) for n in re.findall(r"Part (\d) of 6", text)}
    if parts:
        miss = [s for s, need in PART2005.items() if not all(n in parts for n in need)]
        return {"form": "2005", "pages": len(d), "missing": miss}
    return {"form": None, "pages": len(d), "missing": None}
