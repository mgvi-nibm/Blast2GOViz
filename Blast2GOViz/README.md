# Blast2GOViz

<img src="man/figures/logo.png" align="right" width="180"/>

## Overview

Blast2GOViz is an R package designed to simplify the analysis and visualization
of Blast2GO functional annotation results.

The package provides:

- Import of Blast2GO annotation files
- Automatic validation
- GO and KEGG summaries
- Publication-quality graphics
- Interactive visualization
- HTML reporting
- Excel export
- Batch processing

## Installation

```r
devtools::install_github(
    "mgvi-nibm/Blast2GOViz"
)
```

## Example

```r
library(Blast2GOViz)

annotation <- read_annotation(
    "blast2go_annotation.tsv"
)

summary <- summarize_go(annotation)

plot_go_bar(summary)
```

## Planned Features

- GO Bar Plot
- GO Dot Plot
- GO Treemap
- GO Pie Chart
- GO Heatmap
- KEGG Bubble Plot
- GO Network
- Interactive Dashboard
- HTML Report
- Excel Report

## License

GPL-3
