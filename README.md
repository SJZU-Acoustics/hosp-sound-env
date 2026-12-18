R code for reproducing the statistical analyses, figures and tables for the manuscript "A global synthesis of hospital sound levels, patient and staff outcomes, and noise-reducing interventions".

## Requirements

- R 4.5+ (developed and verified on R 4.5.3)

- CRAN packages: `tidyverse`, `metafor`, `clubSandwich`, `lme4`, `lmerTest`, `patchwork`, `scales`, `ggtext`, `magick`, `jsonlite`, `readxl`

- Install:

  ```r
  install.packages(c("tidyverse", "metafor", "clubSandwich", "lme4", "lmerTest",
                     "patchwork", "scales", "ggtext", "magick", "jsonlite", "readxl"))
  ```

- Typical install time: a few minutes on a normal desktop with binary CRAN packages (longer if compiled from source). No non-standard hardware is required.

- Optional, for the map panel of Figure 1 only: the R packages `xml2` and `svglite`, Python 3 with PyMuPDF, Ghostscript, `rsvg-convert` (librsvg) and `pdftoppm` (Poppler), and the base map described in `data/basemap/README.md`.

## Data

The analysis reads a single input: the Mendeley Data workbook
`Global_hospital_sound_environment_evidence.xlsx`.

1. Download it from Mendeley Data, **DOI [10.17632/yc7hrhn4hd](https://doi.org/10.17632/yc7hrhn4hd)** (CC BY 4.0).
2. Place the `.xlsx` file in the `data/` folder (see `data/README.md`).

The workbook holds the nine data tables that underlie the manuscript: the 686 included reports, the sound levels of hospital spaces with their measurement conditions, the levels of individual sources, the outcome records, the personal exposure of staff, the frequency-band records, the questionnaire and qualitative records, and the counts of the selection flow. Each report has an identifier `R001`–`R686` and the label used in the Supplementary Information. The full texts of the reports and the Web of Science and Scopus search exports are not redistributed (publisher and database terms).

The map panel of Figure 1 is drawn on the standard world map of the Ministry of Natural Resources of China, GS(2020)4403, which is not redistributed here. Without it the pipeline runs in full and writes Figure 1 with panels b–d only; `data/basemap/README.md` gives the source of the file.

## File structure

- `run_all.R` — master script: loads the workbook, runs every analysis module, and writes every figure and table.
- `load_data.R` — reads the nine data sheets from the workbook into `intermediate/data/`.
- `code/helpers.R`, `code/plot_style.R`, `code/si_helpers.R` — shared paths, random-effects pooling and effect-size functions, plot styling, and the formatting of the Supplementary Tables.
- `code/income_groups.R`, `code/measurement_context.R` — World Bank income groups of the countries, and the measurement-condition records with the comparisons against WHO reference values.
- `code/analysis/` — 20 analysis modules, run in numeric order; later modules read the results of earlier ones.
  - `01` reports, records, countries and years · `02` pooled sound level of each functional unit · `03` change in sound level after interventions · `04` personal exposure of staff · `08` income groups · `10` comparisons with WHO reference values · `15`/`16` intervention categories and small-study effects · `17` sensitivity to occupancy · `18`/`19` associations between noise and patient and staff outcomes, occupational action levels · `21` mixed model of sound level by unit · `23` paired day and night levels · `24` tests across intervention categories · `25` associations pooled at report level · `26` patient and staff outcomes after interventions · `27` measurement conditions, joint model and time trend · `28` metrics, frequency bands, questionnaires and qualitative records · `29` levels of individual sources · `30` sound level by income group.
- `code/figures/` — the display items: `fig1`–`fig5`, `fig1a_geography` (map panel of Figure 1), `tab1` (Table 1), `si_flow` (Supplementary Fig. S1), `si_corpus_table` (the list of included reports) and `si_tables` (the other Supplementary Tables and the numbers quoted in the Supplementary Methods). `code/figures/text/` holds the row selections and wording of three descriptive Supplementary Tables; `code/figures/fig1a/` holds the list of map features of each country and the script that reads the base map.

## Usage

From the repository root:

```bash
Rscript run_all.R
```

The full pipeline runs in about one minute on a normal desktop. Outputs are written to:

- `output/figures/` — Figures 1–5 and Supplementary Fig. S1 (PNG, 600 dpi)
- `output/tables/` — Table 1 and the Supplementary Tables (LaTeX row fragments and CSV)
- `output/source-data/` — the data behind every figure panel and table (CSV)

The log of each script is written to `intermediate/logs/`.

## Notes

- Two-stage unit-level random-effects pooling uses restricted maximum likelihood, and intervention level changes use the DerSimonian–Laird estimator (with restricted maximum likelihood and Paule–Mandel sensitivity checks); multilevel and robust-variance models use `metafor` and `clubSandwich`, and the mixed models use `lme4` and `lmerTest`.
- Each script runs in its own R session. Point jitter in the figures is seeded, so repeated runs give identical files.
- To choose the Python interpreter for the map panel, set the environment variable `PYTHON` (default `python3`).
- `intermediate/` (workbook sheets as CSV, analysis results and logs) and `output/` are produced at run time and are safe to delete.

## License

Code in this repository is released under the MIT License (see `LICENSE`). The input data are archived separately under CC BY 4.0 at Mendeley Data (DOI [10.17632/yc7hrhn4hd](https://doi.org/10.17632/yc7hrhn4hd)).
