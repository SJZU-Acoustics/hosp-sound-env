# Data

This folder holds the single input to the analysis: the Mendeley Data workbook.

1. Download `Global_hospital_sound_environment_evidence.xlsx` from
   Mendeley Data — **DOI [10.17632/yc7hrhn4hd](https://doi.org/10.17632/yc7hrhn4hd)** (CC BY 4.0).
2. Place the `.xlsx` file in this `data/` folder. It must be the only `.xlsx` file here.
3. From the repository root, run `Rscript run_all.R`.

The workbook contains nine data sheets — `study_master`, `space_noise`,
`measurement_context`, `source_profile`, `effect_outcomes`, `personal_dose`,
`spectral_evidence`, `perception_evidence`, `selection_flow` — plus a sheet
summary and variable and category dictionaries. `load_data.R` reads the nine
data sheets; the remaining sheets are documentation.

The workbook itself is not stored in this repository — it is openly archived at
the DOI above.

The optional base map for the map panel of Figure 1 goes in `basemap/` (see
`basemap/README.md`).
