# Thresholds, Gaussian Geometry & Traffic Data
**R · Otsu-style thresholding · Classification diagnostics**

Three linked explorations in one base-R script: how Gaussian mass changes with dimension, where a speed threshold minimizes mixed variance, and how false alarms and missed detections trade off.

## Reproduce

Requires R; the script uses base R functions without additional packages. Run from the repository root:

```bash
Rscript HW_01_Chang_Ethan.R
```

The script recursively loads `Data_*.csv` files from `TRAFFIC_STATIONS_2251/`. Retain that directory structure.

## Outputs

| File generated | Analysis |
| --- | --- |
| `partA_plot.png` | Fraction of Gaussian points within one unit of the origin, dimensions 1–6 |
| `partB_plot.png` | Mixed variance across speed thresholds 45–85 |
| `partC_plot.png` | False-alarm and missed-detection fractions |
| `writeup2_barplot.png` | Speed histogram grouped by intent |

[Analysis source](HW_01_Chang_Ethan.R) · [Original report](HW_01_Chang_Ethan.pdf)

## Reading the results

The traffic experiment groups intent codes 0 and 1 as non-aggressive and code 2 as aggressive. Speeds are rounded before thresholding. The plotted “total mistakes” is the **sum of the two class-conditional error fractions**, not an overall sample-weighted error rate.

The Gaussian experiment is random and does not set a seed, so its figure can vary between runs. Generated PNGs are overwritten on rerun. This is coursework analysis of the supplied data, not a deployed driver-behavior classifier.
