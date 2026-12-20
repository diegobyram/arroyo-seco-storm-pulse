# Arroyo Seco Storm Pulse Simulation

GEOG 576 final project analyzing the largest complete precipitation event in the Arroyo Seco NR Soledad watershed, California.

## Project contents

- `arroyo_seco_storm_pulse_report.qmd` — Quarto source report
- `arroyo_seco_storm_pulse_report.html` — rendered HTML report
- `arroyo_seco_storm_pulse_final.R` — reproducible R script
- `arroyo_seco_event_with_effective_precipitation(1).csv` — processed event data
- `arroyo_seco_network_metrics(1).csv` — network summary metrics
- `arroyo_seco_network_pulse_states.csv` — modeled pulse states
- `arroyo_seco_storm_pulse(1).gif` — looping storm-pulse animation
- `arcgis_data.zip` — ArcGIS Pro source layers

## Methods

The project uses a synthetic stream network prepared in ArcGIS Pro. Reaches were characterized by length, Strahler stream order, endpoint elevation, and slope. Effective precipitation was calculated using a runoff coefficient of 0.1576.

A length-based travel-time model was calibrated to a 14.15-hour watershed lag target. The animation synchronizes the modeled network pulse with observed USGS-11152000 discharge and hourly precipitation from the MRY station.

## Limitations

The MRY precipitation station is approximately 60 km from the watershed center and is used as a precipitation proxy. The runoff coefficient is applied uniformly throughout the watershed. The travel-time model is conceptual and does not represent physical velocity or reach-scale discharge.

## Zenodo archive

DOI: https://doi.org/10.5281/zenodo.25438297](https://doi.org/10.5281/zenodo.25438297
