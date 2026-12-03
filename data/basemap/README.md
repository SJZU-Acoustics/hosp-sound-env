# Base map (optional)

The map panel of Figure 1 colours the countries of the standard world map of
the Ministry of Natural Resources of China, review number GS(2020)4403
(1:140,000,000, EPS edition), by the number of reports. The map file is not
redistributed in this repository.

To draw the panel:

1. Download the EPS edition of the map from the Ministry's standard map service,
   <http://bzdt.ch.mnr.gov.cn/browse.html?picId=4o28b0625501ad13015501ad2bfc0444>.
2. Save the downloaded zip archive, without unpacking it, in this folder as
   `GS-2020-4403-EPS.zip`.
   SHA-256: `1a2fd49675820548f30da6b2da123e6122ccae345d2190db4ed16d43d6ac5431`
3. Install the optional tools listed in the main `README.md`.
4. From the repository root, run `Rscript run_all.R`.

Without the file, `run_all.R` still runs in full: the country counts are written
to `output/source-data/fig1a.csv`, and `output/figures/fig1_landscape.png`
contains panels b–d only.
