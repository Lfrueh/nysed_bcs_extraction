"""
Schema helpers shared by bcs.extract.

The schema (schema/bcs_schema.json, built by 01_make_schema.R) is a JSON Schema in which every
extracted leaf field is wrapped as {"value": ..., "confidence": "H"|"M"|"L"}. Free-text comment
fields and the two metadata keys (form_version, extraction_notes) are left unwrapped.
Which form year asks which field comes from schema/field_list.csv (column form_years), so there
is a single source of truth: 01_make_schema.R.
"""
import csv
import json

from bcs import config

META = ("form_version", "extraction_notes")          # top-level keys that are metadata, not form content
SCHEMA = json.load(open(config.SCHEMA_FILE))
FORM_YEARS = {tuple(r["path"].split(".")): r["form_years"] for r in csv.DictReader(open(config.FIELD_LIST))}


def is_wrapped(n):
    """True if schema node n is a {value, confidence} wrapper."""
    return set(n.get("properties", {})) == {"value", "confidence"}


def leaf_paths(node=SCHEMA, p=()):
    """yield (path tuple, description) for every leaf (wrapped leaf or plain scalar/array)."""
    for k, v in node["properties"].items():
        q = p + (k,)
        if v.get("type") == "object" and not is_wrapped(v):
            yield from leaf_paths(v, q)
        else:
            d = (v["properties"]["value"].get("description") if is_wrapped(v) else v.get("description")) or ""
            yield q, d


def applicable(path, form):
    """Is schema field `path` (tuple) asked on a form of year `form` ("2005"/"2010")? Unknown form -> True."""
    if form not in ("2005", "2010"):
        return True
    return FORM_YEARS.get(tuple(path), "both") in ("both", form)
