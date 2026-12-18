# Figure Reproduction Scripts

This repository contains R scripts to reproduce the four figures from the paper.

## Files

- Fig 1.R → generates Fig 1.png
- Fig 2.R → generates Fig 2.png
- Fig 3.R → generates Fig 3.png
- Fig 4.R → generates Fig 4.png

## Required packages

### R version
- R ≥ 4.6.0 (tested with recent versions)

### Required R packages
```r
install.packages(c("tidyverse", "ggh4x", "ggtext", "ggpattern", "patchwork", "legendry"))
```

## How to run

Put all the .R scripts and the corresponding .rds data files in the same folder.
Open R or RStudio.
Set the working directory to this folder.
Run the scripts one by one:

``` r
source("Fig 1.R")
source("Fig 2.R")
source("Fig 3.R")
source("Fig 4.R")
```

The figures will be saved as PNG files in the same folder.
