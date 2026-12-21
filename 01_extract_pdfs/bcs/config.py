"""
Central configuration for the BCS extraction (Python side: the paid API step only).

Everything the extraction scripts share lives here: folder paths, model ids, prices, the extraction
PROMPT (read from config/extraction_prompt.txt) and the tool definition sent to the API.
Scripts import it with `from bcs import config`.

Changing the prompt or the schema changes every result downstream, so treat both as frozen once a
comparison run has started (see README).
"""
import json
import os
from pathlib import Path

# ----------------------------------------------------------------------------------------------
# Paths (absolute, derived from this file's location, so scripts work from any directory)
# ----------------------------------------------------------------------------------------------
ROOT = Path(__file__).resolve().parent.parent
PDF_DIRS = {"2005": ROOT / "BCS_2005", "2010": ROOT / "BCS_2010"}     # one folder per form year
SCHEMA_DIR = ROOT / "schema"
SCHEMA_FILE = SCHEMA_DIR / "bcs_schema.json"          # sent to the model ({value, confidence} wrapped); built by 01_make_schema.R
FIELD_LIST = SCHEMA_DIR / "field_list.csv"            # one row per field, with the form years that ask it
PROMPT_FILE = ROOT / "config" / "extraction_prompt.txt"
SAMPLE_LIST = ROOT / "config" / "validation_sample.csv"   # the 20 hand-extracted PDFs (year, file_name)
RUNS_DIR = ROOT / "runs"                              # runs/<model id>/<year>/<pdf stem>.json
RESULTS_DIR = ROOT / "results"


def load_env():
    """Read ANTHROPIC_API_KEY from <project>/.env into os.environ (never overrides an existing value)."""
    env = ROOT / ".env"
    if env.exists():
        for line in env.read_text().splitlines():
            if "=" in line and not line.startswith("#"):
                k, v = line.split("=", 1)
                os.environ.setdefault(k.strip(), v.strip())


# ----------------------------------------------------------------------------------------------
# Models compared (short name -> API model id)
# ----------------------------------------------------------------------------------------------
MODELS = {"haiku": "claude-haiku-5-5", "sonnet": "claude-sonnet-5-5",
          "opus": "claude-opus-5-5", "fable": "claude-fable-5-1"}
DEFAULT_MODEL = MODELS["haiku"]

# USD per million tokens: (input, cache write = 1.25 x input, cache read, output).
# ASSUMPTIONS: published list prices as of 2026-10; the Haiku cache-read price (10% of input) is an
# assumption. Haiku 5.5 has a higher rate when a single request's prompt exceeds 100K tokens.
# Check real spend against the Anthropic Console usage page.
PRICE = {"claude-haiku-5-5": (0.10, 0.125, 0.01, 0.50),
         "claude-sonnet-5-5": (2.0, 2.5, 0.20, 10.0),
         "claude-opus-5-5": (4.0, 5.0, 0.20, 20.0),
         "claude-fable-5-1": (10.0, 12.5, 0.25, 50.0)}
PRICE_HAIKU_LONG = (0.50, 0.625, 0.05, 2.50)   # Haiku rate above 100K prompt tokens per request
BATCH_DISCOUNT = 0.5                           # Message Batches API is billed at half price


def request_cost(model, usage):
    """USD cost of ONE API request from its usage dict (input / cache_creation / cache_read / output)."""
    p = PRICE[model]
    prompt = (usage["input_tokens"] + usage["cache_read_input_tokens"]
              + usage["cache_creation_input_tokens"])
    if model == "claude-haiku-5-5" and prompt > 100_000:
        p = PRICE_HAIKU_LONG
    return (usage["input_tokens"] * p[0] + usage["cache_creation_input_tokens"] * p[1]
            + usage["cache_read_input_tokens"] * p[2] + usage["output_tokens"] * p[3]) / 1e6


# ----------------------------------------------------------------------------------------------
# Extraction prompt (config/extraction_prompt.txt) and the record_survey tool
# ----------------------------------------------------------------------------------------------
PROMPT = PROMPT_FILE.read_text()


def load_tool():
    """The record_survey tool definition: our JSON schema as the tool's input_schema.

    `cache_control` on the tool lets the (identical) schema + prompt prefix be cached across PDFs.
    Strict tool use (`strict: true`) did not compile for the earlier 582-field schema; it has not been
    tried on this smaller one (validate-and-retry in bcs/extract.py covers missing keys instead).
    """
    schema = json.loads(SCHEMA_FILE.read_text())
    schema.pop("$schema", None)
    schema.pop("title", None)
    return {"name": "record_survey",
            "description": "Record the fields extracted from one Building Condition Survey.",
            "input_schema": schema,
            "cache_control": {"type": "ephemeral"}}
