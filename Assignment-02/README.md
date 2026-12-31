# Non-Compete Agreements and Worker Outcomes

**Evidence from state-level enforceability changes in the United States**

This project asks how changes in the enforceability of non-compete agreements (NCAs) affect workers' wages and job mobility. It uses a difference-in-differences (DiD) design covering six treatment states between 2004 and 2014.

## Files

| File | Description |
|---|---|
| `Report.pdf` | Full report, including the data appendix and a non-technical summary |
| `Fantastic_Four.R` | Data cleaning, charts, regressions, event studies, and robustness checks |
| `Data/J2J Flow 50 States 2004-2020.xlsx` | Quarterly job-to-job flows by state |
| `Data/NCA_enforceability_normalised_2004_2014.csv` | Annual NCA enforceability index by state |
| `Data/Data File 00006.csv` | Individual wage data. **Excluded from this repository**, see [Getting the wage data](#getting-the-wage-data) |

## Data sources

| Data | Source | Coverage in file | Used for |
|---|---|---|---|
| Wages and worker characteristics | [IPUMS CPS](https://cps.ipums.org/cps/), Annual Social and Economic Supplement (ASEC) | 2000 to 2016, 50 states and DC, 3,441,921 records | Weekly wages and individual controls |
| Job-to-job flows (J2J) | [Job-to-Job Flows Explorer](https://j2jexplorer.ces.census.gov/), US Census Bureau, generated 12 April 2026 (release R2026Q1) | 2004 Q1 to 2020 Q4, 50 states and DC | Job mobility, summed to annual totals |
| NCA enforceability index | [Replication data](https://doi.org/10.7910/DVN/37A0L2) for Johnson, Lavetti, and Lipsitz (2025), Harvard Dataverse | 2004 to 2014, 50 states and DC | Treatment variable, normalised from 0 to 1 |

The analysis uses 2004 to 2014 from each source.

### Getting the wage data

IPUMS restricts redistribution of its data, so the CPS extract is left out. To recreate it:

1. Register for a free account at [cps.ipums.org](https://cps.ipums.org/cps/).
2. Select the ASEC samples for 2000 to 2016.
3. Select these variables: `YEAR`, `STATEFIP`, `ASECWT`, `AGE`, `SEX`, `RACE`, `OCC`, `IND`, `UHRSWORKT`, `EDUC`, `WKSWORK1`, and `INCWAGE`.
4. Download the extract as a CSV and name it `Data File 00006.csv`.

IPUMS revises its data over time, so a new extract may differ slightly from the original.

## Method

- **Treatment states:** those whose index changed by more than 2.5%, with enough years of data before and after the change.
- **Control group:** 31 states and DC, all with a constant index score throughout the period.
- **Model:** two-way fixed effects (state and year), with standard errors clustered by state.
- **Checks:** event studies, joint tests of pre-trends, state-specific trends, a binary treatment indicator, and separate models for each state.

| Model | Treatment states | Policy year | Change in enforceability |
|---|---|---|---|
| A | Louisiana and Idaho | 2008 | Increase |
| B | Arkansas | 2008 | Decrease |
| C | Georgia | 2010 | Increase |
| D | South Carolina and Montana | 2010 | Decrease |

## Key findings

- **Georgia gives the most reliable result.** Its 2010 increase in enforceability is associated with lower wages (coefficient -0.0992, SE 0.0211) and fewer job-to-job moves.
- **Causal interpretation is limited.** Georgia's wage model is the only wage model to pass the pre-trends test (p = 0.72), and its job mobility model does not pass.
- **Small policy changes give implausible estimates.** The index moved by about 3% in Louisiana and Arkansas, so their coefficients should be read with caution.

## Running the code

1. Install the R packages:

   ```r
   install.packages(c("tidyverse", "stargazer", "AER", "sandwich", "lmtest",
                      "scales", "readxl", "haven", "ggrepel", "fixest"))
   ```

2. Recreate the wage data as described above.
3. Place copies of `Data File 00006.csv` and `NCA_enforceability_normalised_2004_2014.csv` in this folder, beside the script. Keep the J2J file in `Data/`.
4. Set this folder as the working directory and run `Fantastic_Four.R`. Charts and results tables are saved to the same folder.

## References

- Flood, S., King, M., Rodgers, R., Ruggles, S., Warren, J. R., Backman, D., Breton, E., Cooper, G., Rivera Drew, J. A., Richards, S., Van Riper, D., and Williams, K. C. W. (2025). *Integrated Public Use Microdata Series, Current Population Survey: Version 13.0* [dataset]. Minneapolis, MN: IPUMS. https://doi.org/10.18128/D030.V13.0
- Johnson, M. S., Lavetti, K., and Lipsitz, M. (2025). The Labor Market Effects of Legal Restrictions on Worker Mobility. *Journal of Political Economy*, 133(9), 2735-2793. https://doi.org/10.1086/736217
- Johnson, M. S., Lipsitz, M., and Lavetti, K. (2024). *Replication Data for: The Labor Market Effects of Legal Restrictions on Worker Mobility* [dataset]. Harvard Dataverse. https://doi.org/10.7910/DVN/37A0L2
- US Census Bureau (2026). *Job-to-Job Flows Explorer* [dataset]. Longitudinal Employer-Household Dynamics Program. https://j2jexplorer.ces.census.gov/

The underlying CPS data are collected by the US Census Bureau and the Bureau of Labor Statistics.

## AI use

Claude was used to help write and debug the R code. The report includes a full AI inventory.
