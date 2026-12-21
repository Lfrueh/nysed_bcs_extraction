#!/bin/bash
# STEP 00 - One-time setup. Run from the project folder:  ./00_setup.sh
# Creates the Python virtual environment and checks the R packages and the API key.
set -e
cd "$(dirname "$0")"
python3 -m venv .venv
.venv/bin/pip install --quiet -r requirements.txt
echo "Python packages installed in .venv/"
Rscript -e 'miss <- setdiff(c("cli","dplyr","jsonlite","openxlsx","pdftools","purrr","readr","readxl","stringr","tidyr"), rownames(installed.packages())); if (length(miss)) cat("MISSING R packages - install with install.packages(c(", paste0("\"", miss, "\"", collapse=", "), "))\n") else cat("R packages OK\n")'
if [ -f .env ] && grep -q '^ANTHROPIC_API_KEY=' .env; then
  echo ".env has ANTHROPIC_API_KEY (needed only for steps 04 and 05)"
else
  echo "NOTE: create .env containing one line:  ANTHROPIC_API_KEY=sk-ant-...   (needed only for steps 04 and 05; keep it out of git)"
fi
if ls BCS_2005/*.pdf >/dev/null 2>&1 && ls BCS_2010/*.pdf >/dev/null 2>&1; then
  echo "Survey PDFs found in BCS_2005/ and BCS_2010/"
else
  echo "NOTE: the survey PDFs are not in BCS_2005/ and BCS_2010/ (too large for git). Download the zipped folders from"
  echo "      https://www.nysed.gov/facilities-planning/building-condition-survey-and-visual-inspection"
  echo "      and unzip them into BCS_2005/ and BCS_2010/ in this folder."
fi
