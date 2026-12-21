# BCS_2015: NYSED spreadsheet (not tracked by git)

The 2015 Building Condition Survey comes as one spreadsheet, `BCS_2015.xlsx` (sheet "Data", 4,413 rows, 748 columns).
It is not committed because it has columns with the contact details of the architect or engineer who signed each form.
Download it from NYSED and save it here under that name:

https://www.nysed.gov/facilities-planning/building-condition-survey-and-visual-inspection

`12_load_2015.R` reads it and `11_crosswalk_2015.R` maps its columns to the extraction schema. The contact columns are
not carried into any output (see `config/private_fields.csv`).
