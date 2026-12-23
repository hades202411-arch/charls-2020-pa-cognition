# Data folder

This folder is intentionally empty.

1. Download the CHARLS 2020 release after registering at <http://charls.pku.edu.cn>.
2. Put the 10 official `.dta` modules in `data/raw/` (`Sample_Infor.dta`,
   `Demographic_Background.dta`, `Health_Status_and_Functioning.dta`,
   `Weights.dta`, `Work_Retirement.dta`, `COVID_Module.dta`,
   `Individual_Income.dta`, `Exit_Module.dta`, `Family_Information.dta`,
   `Household_Income.dta`).
3. Run the R scripts from the repository root. `data/raw/` is ignored by git, so
   the raw CHARLS files will not be committed.

The cleaned participant-level dataset (`clean_dataset.csv`, N = 14,248) is not
distributed with this repository. It is rebuilt by the R pipeline and can also
be requested from the corresponding author.
