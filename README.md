# Efficient Prior Sensitivity and Tipping-point Analysis for Medical Research: Revisiting Sampling Importance Resampling

This repository contains the code used to completion the case study in a manuscript entitled "Efficient Prior Sensitivity and Tipping-point Analysis for Medical Research: Revisiting Sampling Importance Resampling" by Tomohiro Ohigashi and Shonosuke Sugasawa.
The following directories are included:

- `IncorporateExternalData`: Contains the R codes and supporting files used to reproduce the analyses described in the ``Tipping-point analysis for incorporating external data'' section of the manuscript.

- `MetaAnalysis`: Contains the R codes and supporting files used to reproduce the analyses described in the ``Sensitivity analysis for nonparametric Bayesian meta-analysis'' section of the manuscript.

## Software Dependencies
See below the R version, operating system, and the versions of all R packages used for running the code for this manuscript.

``` r
> sessionInfo()
R version 4.4.2 (2024-10-31 ucrt)
Platform: x86_64-w64-mingw32/x64
Running under: Windows 11 x64 (build 26100)

Matrix products: default


locale:
[1] LC_COLLATE=Japanese_Japan.utf8  LC_CTYPE=Japanese_Japan.utf8   
[3] LC_MONETARY=Japanese_Japan.utf8 LC_NUMERIC=C                   
[5] LC_TIME=Japanese_Japan.utf8    

time zone: Asia/Tokyo
tzcode source: internal

attached base packages:
[1] grid      stats     graphics  grDevices utils     datasets  methods   base     

other attached packages:
 [1] LearnBayes_2.15.1 jarbes_2.2.5      GGally_2.2.1      R2jags_0.8-9      rjags_4-16       
 [6] mcmcplots_0.4.3   coda_0.19-4.1     gridExtra_2.3     lubridate_1.9.4   forcats_1.0.0    
[11] stringr_1.5.1     dplyr_1.1.4       purrr_1.0.4       readr_2.1.5       tidyr_1.3.1      
[16] tibble_3.2.1      ggplot2_3.5.2     tidyverse_2.0.0   extraDistr_1.10.0 cmdstanr_0.8.0   

loaded via a namespace (and not attached):
 [1] denstrip_1.5.5       gtable_0.3.6         tensorA_0.36.2.1     xfun_0.51           
 [5] processx_3.8.6       lattice_0.22-6       tzdb_0.4.0           vctrs_0.6.5         
 [9] tools_4.4.2          ps_1.9.0             generics_0.1.3       parallel_4.4.2      
[13] pkgconfig_2.0.3      checkmate_2.3.2      RColorBrewer_1.1-3   distributional_0.5.0
[17] lifecycle_1.0.4      compiler_4.4.2       munsell_0.5.1        httpuv_1.6.15       
[21] htmltools_0.5.8.1    later_1.4.1          pillar_1.10.2        MASS_7.3-61         
[25] sessioninfo_1.2.3    boot_1.3-31          abind_1.4-8          mime_0.12           
[29] posterior_1.6.1      ggstats_0.9.0        tidyselect_1.2.1     digest_0.6.37       
[33] stringi_1.8.7        fastmap_1.2.0        colorspace_2.1-1     cli_3.6.4           
[37] magrittr_2.0.3       withr_3.0.2          promises_1.3.2       scales_1.3.0        
[41] backports_1.5.0      timechange_0.3.0     ggExtra_0.10.1       hms_1.1.3           
[45] shiny_1.10.0         evaluate_1.0.3       knitr_1.49           miniUI_0.1.1.1      
[49] rlang_1.1.5          Rcpp_1.0.14          xtable_1.8-4         glue_1.8.0          
[53] rstudioapi_0.17.1    jsonlite_1.9.1       R6_2.6.1             plyr_1.8.9          
[57] R2WinBUGS_2.1-22.1   sfsmisc_1.1-20      

```
