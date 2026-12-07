# Climate and antimicrobial resistance: main figures

This repository contains the numerical display data and plotting scripts for the main figures of a systematic review of climatic factors and antimicrobial resistance.

| Figure | Content | Script | Plotting data |
| --- | --- | --- | --- |
| 1A | Geographic distribution of included studies | `scripts/plot_figure1a.R` | `data/figure1a_country_counts.csv` |
| 1B | Study design, climate factors and sample sources | `scripts/plot_figure1b.py` | `data/figure1b_nodes.csv`, `data/figure1b_links.csv` |
| 2 | Ambient temperature and clinical resistance | `scripts/plot_figure2.R` | `data/figure2_*.csv`, `data/figure2_note.txt` |
| 3 | Hydrological evidence synthesis | `scripts/plot_figure3.R` | `data/figure3_*.csv` |

Run each script from any working directory. The scripts write PDF and PNG figures into a local `figures/` directory; Figure 1B also writes SVG. Figure 1A uses Natural Earth boundaries supplied by `rnaturalearth`.

The R scripts use `dplyr`, `ggplot2`, `grid`, `readr`, `rnaturalearth` and `sf`. The Python script uses Matplotlib.
