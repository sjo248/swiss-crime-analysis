# Swiss Crime Profiles: A Correspondence Analysis

**Stephanie Jordan | University of St. Gallen (HSG) | 2020**

## Overview

This repository contains the original R code and supporting materials developed for my undergraduate dissertation in Economics:

*The Impact of Age and Residence Status on Crime Profiles in Switzerland — A Correspondence Analysis on Swiss Crime Data.*

The dissertation was awarded a grade of **5.5/6**.

The research investigates associations between offence categories, age and residence status in Switzerland using multivariate statistical methods.

## Data

The analysis uses data from the Swiss Federal Statistical Office (FSO) covering the period 2009–2019.

The data are aggregated according to:

- 20 offence categories based on the Swiss Criminal Code
- Six age groups
- Three residence-status groupings

## Methodology

- Data cleaning, transformation and aggregation
- Construction of multidimensional contingency tables
- Correspondence analysis (CA)
- Singular value decomposition (SVD)
- Eigenvalue and inertia calculations
- Chi-squared statistics and standardised residuals
- Row and column profiles, masses and contributions
- Symmetrical and asymmetrical biplots
- Dimensionality reduction and statistical visualisation

The analysis is exploratory and examines associations between categories of recorded defendants rather than estimating individual crime risks or causal relationships.

## Repository Contents

| File | Description |
|---|---|
| `together.R` | Data preparation, correspondence analysis and matrix-based statistical calculations |
| `crime_visualisation.R` | Additional analysis and visualisations |
| `ErlEV.R` | Eigenvector calculations and graphical illustration |
| `makeTable2.R` | Correspondence analysis demonstration |
| `Crime1.RData` | Original saved R data |
| `CrimeF.RData` | Original saved R data |
| `Tables.tex` | Original statistical tables |
| `References.bib` | Academic references |

## Selected Results and Visualisations

The following figures are taken directly from the original 2020 dissertation.

### Pearson Residuals

![Pearson residuals](figures/figure10_pearson_residuals.png)

### Symmetrical Correspondence Analysis Biplot

![Symmetrical biplot](figures/figure11_symmetrical_biplot.png)

### Reduced Correspondence Analysis Biplot

![Reduced biplot](figures/figure14_reduced_biplot.png)

### Asymmetrical Correspondence Analysis Biplot

![Asymmetrical biplot](figures/figure16_asymmetrical_biplot.png)

[View all eight original figures](figures/)




## Software

R, with the following packages:

- tidyverse
- FactoMineR
- factoextra
- ggplot2
- ca
- gplots
- corrplot
- rgl
- mvtnorm
- xtable

## Data Source

[Swiss Federal Statistical Office — STAT-TAB](https://www.pxweb.bfs.admin.ch/)

## Project History and Reproducibility

The research was originally conducted in 2020 and archived on GitHub in December 2026.

The original scripts have been preserved without substantive modifications. The original input file (`together.csv`) and helper script (`make_Kont.R`) are currently unavailable. Consequently, this repository constitutes an archive of the original research rather than a complete, independently executable replication package.

## Author

Stephanie Jordan  
BA Economics, University of St. Gallen (2020)
