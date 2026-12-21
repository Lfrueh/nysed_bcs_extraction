# AI extraction: what was done, step by step

Plain-language log of how the BCS values were pulled from the 2005 and 2010 PDFs
with Claude models (and how 2015 was added from the spreadsheet). The numbered
scripts are in this folder; `README.md` has the tables and caveats.

## Phase 0. Earlier attempt (not used)

1. A first regex-based extraction and a 582-field AI attempt existed. They are
   not part of this repository.
2. I restarted with a smaller, focused scheme: only the variables needed for the
   asthma / PM2.5 / temperature study.

## Phase 1. Define what to extract

3. `01_make_schema.R`: built one JSON schema (188 fields) for both form years
   (2005 and 2010-11): identification and occupancy, reviewer, overall ratings,
   indoor air quality (mold, moisture, ventilation, IAQ plan), seven HVAC
   systems, roof / wall / foundation / window / skylight leak and water items,
   2010 carpet, appearance, cleanliness, vermin. Every value is
   `{value, confidence}`. Fields that only one year asks are marked in
   `schema/field_list.csv`.
4. Rule: **extract exactly what is printed** ("Yes", "S - Satisfactory", "NF").
   Mapping to Y / N / U / X codes happens afterwards in `config/code_map.csv`,
   so the raw answer is never lost.
5. `config/extraction_prompt.txt`: the instructions the model gets with each PDF
   (v1 in `config/prompt_history/`, v2 is current; v2 was written after reading
   the v1 errors).

## Phase 2. Build the test set (ground truth)

6. `02_draw_sample.R`: scanned the PDF text layers for mold answers and drew
   20 PDFs (10 per year: 4 with a mold "Yes" plus 6 random, because visible mold
   is rare, about 2% of 2005 forms, and a random 10 would have none). Also drew a
   100-PDF pilot list that contains them.
7. `03a_make_validation_form.R`: made a blind spreadsheet form (one column per
   PDF, one row per field) with no model output visible. `03b_carry_over_entries.R`
   rebuilds the form after layout changes and carries your entries over.
8. Hand extraction of the 20 PDFs. The 2005 sheet was entered by hand. The 2010
   cells for PDFs 5 to 10 were pre-filled from the PDF text and drawn checkmarks
   by a script, then verified field by field. An audit of the hand entries
   against the PDFs found 23 wrong cells of 1,370 (2005) and 6 of 514 (2010);
   all were corrected.

## Phase 3. Run the models and pick one

9. `04_run_extraction.py`: sends each PDF to a model, resumable, with a spend cap
   (`--max-cost`). A validate-and-retry layer (`bcs/extract.py`) recovers
   sections returned as strings, repeats malformed answers (at most twice) and
   re-asks only for sections the model left out. Cost is logged in
   `runs/cost_log.csv`. `05_estimate_cost.py` gives a free estimate first.
10. Ran Haiku 5.5, Sonnet 5.5 and Opus 5.5 on the 20 hand-extracted PDFs (and
    Haiku on the 100-PDF pilot).
11. `06_build_tables.R`: converted each model's JSON into long and wide tables,
    applied `code_map.csv` and added quality flags (`key_missing`,
    `not_asked_but_filled`, `off_list`, `review_M`, `review_L`).
12. `07_score_handextraction.R` and `08_compare_models.R`: scored every model on
    the 2,900 cells of the 20 PDFs and projected cost to all 8,716 PDFs.
13. Result: all three models agreed with the hand extraction on about 99.9% of
    cells (0 to 1 real errors each). Cost per PDF was $0.008 (Haiku), $0.145
    (Sonnet), $0.283 (Opus). **Decision: Haiku for everything**, Sonnet as the
    fallback where Haiku leaves things out; Opus skipped.
14. Caveat recorded: the test cells are mostly easy, and prompt v2 was tuned on
    the same 20 PDFs, so the scores are somewhat optimistic.

## Phase 4. Calibrate the second look

15. Ran Sonnet (Batch API, half price, effort low) on the 80 pilot PDFs that have
    no hand extraction and compared it with Haiku. 13,240 cells compared; 75
    real differences in 22 PDFs. Where checked against the PDFs, Sonnet was right
    almost every time.
16. Worked out which Haiku signals predict those differences: a missing key
    after retries (47 of 75), a blank yes/no or rating (34 of 75), and M/L
    confidence labels (12 of 75). Together they catch 67 of 75. This became the
    re-read rule: **a Sonnet pass where Haiku left keys missing or yes/no answers
    blank.**
17. Found that checkbox groups (grades, building uses, heat source, technology,
    non-instructional spaces) are the weakest field type for both models.

## Phase 5. Full run

18. Ran Haiku with `--batch --confirm-spend` on all remaining PDFs in four random
    chunks (`config/full_run_chunk1-4.csv`): 8,612 PDFs, $38.87.
19. `09_read_checkboxes.py`: read the checkbox groups exactly from the checkmarks
    drawn in the PDF (no model, no cost) and used these values in place of the
    models' answers (56,485 cells).
20. Sonnet fallback: re-extracted the 367 PDFs where Haiku still had missing
    fields (`config/sonnet_fallback_missing_keys.csv`), $26.51. All complete.
21. `10a_merge_sources.R`: for each PDF and field, took the value from the best
    source that has it: checkbox reader, then Sonnet, then Haiku (then, for 2015,
    the NYSED spreadsheet, see step 24).
22. `10b_flag_cells.R` and `10c_pdf_status.R`: flagged cells (`blank_yn`,
    `conflict` between Haiku and Sonnet, `off_list`, `key_missing`) and
    wrote a per-PDF status plus the re-read lists
    (`config/reread_blank_yn.csv`, `config/reread_missing_keys.csv`).
23. Second Sonnet pass: re-read the 1,478 PDFs with a blank yes/no or rating
    (Batch API, effort low, `config/reread_blank_yn.csv`). It finished with all
    1,478 complete (a 37-PDF retry batch was needed) for $100.98. After
    re-running 06 and 10a to 10c, no PDFs remain on the re-read lists.

## Phase 6. 2015 (no AI needed)

24. The 2015 survey is a spreadsheet, so `11_crosswalk_2015.R` mapped its
    columns to the schema fields (167 of 188 map 1:1; two 2015 questions merge
    older ones and are kept as their own variables) and `12_load_2015.R` loaded
    the 4,272 submitted buildings into the same long layout, source
    `nysed_excel_2015`.

## Final result

- `runs/tables/merged_long.csv`: 2,156,283 cells on 12,988 building-years,
  with `value_raw`, `value_clean`, `confidence`, `source` and flags.
- Source of the values: Haiku 1,090,487; Sonnet 295,887; 2015 spreadsheet
  713,424; checkbox reader 56,485.
- Where Sonnet left a cell blank that Haiku answered (426 cells), the merge
  keeps Haiku's answer and marks `flag_sonnet_blank`. Checked against the PDF
  text layer: 93% of the longer Haiku values appear in the text (33% by chance).
- Flags that remain: 4,766 `blank_yn` cells, all of them cells where **Sonnet
  also** left the answer blank (4,591 in 2005, 175 in 2010), which suggests the
  form itself had no answer; 253 Haiku-vs-Sonnet `conflict` cells; 636
  `off_list` cells. `03_clean_data/01_pivot_and_flag.R` sets flagged cells to NA
  and keeps the reason.
- Cost (model API calls, from `runs/cost_log.csv`): Haiku $39.7, Sonnet $136,
  Opus $5.66, about $181 in total.

## Things to keep in mind

- Accuracy was measured on only 20 hand-extracted PDFs. The remaining PDFs are
  checked only through completion, retries, flags and Haiku-vs-Sonnet
  agreement.
- Free-text comments were extracted but not hand-scored.
- 2005 roof condition reads "E" in the PDF text itself for about 80% of
  buildings (probably a form default), so re-extraction cannot fix it. It is
  kept as extracted and flagged as unreliable in `03_clean_data`.
- Still open from the README: a fresh hand extraction of about 10 more PDFs
  to test prompt v2 untouched.
