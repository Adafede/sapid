

<!-- README.md is generated from README.qmd. Please edit that file -->

# sapid <img src="https://raw.githubusercontent.com/adafede/sapid/main/man/figures/logo.svg" align="right" height="139" />

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/adafede/sapid/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/adafede/sapid/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/adafede/sapid/graph/badge.svg)](https://app.codecov.io/gh/adafede/sapid)
[![r-universe
badge](https://adafede.r-universe.dev/sapid/badges/version?&color=blue&style=classic.png)](https://adafede.r-universe.dev/sapid)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.14616395.svg)](https://doi.org/10.5281/zenodo.14616395)
<!-- badges: end -->

A Strategy to Analyze Plant Extracts Taste in Depth (SAPID).

`sapid` links what a trained panel tastes in the fractions of a plant
extract to the chemistry of those fractions. It combines sensory data
(free profiling, napping, modulation of a Chasselas wine, 3-AFC
detection threshold) with LC-MS features, charged aerosol detection
(CAD), TIMA annotations and 1D proton NMR. It accompanies the study of
*Swertia chirayita* published in *Current Research in Food Science*
(<https://doi.org/10.1016/j.crfs.2025.101043>).

## Installation

``` r
if (!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager", repos = "https://cloud.r-project.org")
}
install.packages(
  "sapid",
  repos = c(
    "https://adafede.r-universe.dev",
    "https://taxonomicallyinformedannotation.r-universe.dev",
    BiocManager::repositories(),
    "https://cloud.r-project.org"
  )
)
```

## Quick start

The sensory tables of the study are bundled, so the sensory analyses run
directly after installation:

``` r
library(sapid)
#> To cite sapid in publications use:  Rutz A (2026). _sapid: A Strategy to Analyze Plant Extracts Taste In
#>   Depth_. R package, version 0.0.0.9002.  Adriano Rutz; Pascale Deneulin; Ivano Tonutti; Benoit Bach and
#>   Jean-Luc Wolfender. (5 April 2025). SAPID: a Strategy to Analyze
#>   Plant Extracts Taste In Depth. Application to the complex taste of
#>   Swertia chirayita (Roxb.) H.Karst. Current Research in Food Science.
#>   doi:10.1016/j.crfs.2025.101043.To see these entries in BibTeX format, use 'format(<citation>,
#> bibtex=TRUE)', or 'toBibtex(.)'.

# French free descriptors to one English vocabulary
harmonize_terms(dictionary_generic, c("amer", "acidité", "ferreux"))
#> [1] "BITTER"   "ACID"     "METALLIC"
```

Figures are written to a file, in the format given by its extension. The
detection threshold of the extract that was fractionated, from a 3-AFC
test:

``` r
fig <- plot_concentration(output = "man/figures/README-concentration.svg")
knitr::include_graphics(fig)
```

<img src="man/figures/README-concentration.svg" style="width:100.0%" />

The taste of the extract as described by the panel (left), and as
reconstituted from the tasting of its fractions (right):

``` r
fig <- plot_informed_tasting(output = "man/figures/README-informed-tasting.svg")
knitr::include_graphics(fig)
```

<img src="man/figures/README-informed-tasting.svg"
style="width:100.0%" />

## What needs which data

| Analysis | Functions | Input |
|----|----|----|
| Descriptor harmonization | `harmonize_terms()`, `harmonize_terms_df()`, `load_consistent_profiles()` | Bundled |
| Sensory figures | `plot_concentration()`, `plot_napping()`, `plot_chasselas_variation()`, `plot_chasselas_modulation()`, `plot_informed_tasting()`, `plot_descriptors_network()`, `plot_matrices()` | Bundled |
| Curve helpers | `geom_sigmoid()`, `sigmoid()` | Any data frame |
| Import of panel spreadsheets | `load_session()`, `get_session_info()`, `prepare_profiles()`, `prepare_napping()`, `prepare_chasselas()`, `prepare_concentration()` | Your `.xlsx`/TSV exports |
| LC-MS, CAD and annotations | `prepare_chemical_profiles()`, `correlate_ion_taste_intensities()`, `plot_correlations()`, `plot_profiles()`, `plot_chromatograms()` | MZmine tables, `.mzML`, CAD peaks, TIMA results |
| NMR clustering | `cluster_nmr()` | Bruker 1D experiments |

The raw files of the study are too large to bundle. The NMR spectra are
at <https://zenodo.org/records/14414272> and the LC-MS/CAD files in
MassIVE (`MSV000096654`).

## Differences from the published article

The defaults were revised after publication:

- `cluster_nmr()` uses Euclidean instead of Canberra distance and
  excludes the whole DMSO signal and water.
- `correlate_ion_taste_intensities()` uses Kendall’s tau_b for every
  pair instead of a Shapiro-Wilk pretest choosing Pearson or Kendall.
- `plot_chasselas_modulation()` uses a BH-adjusted Pratt signed-rank
  test instead of an unadjusted sign test.
- `plot_informed_tasting()` no longer weights ratings by fraction mass:
  the concentrations tasted were already proportional to it.
- Taste intensity of a fraction is the mean rating per juror instead of
  the sum over panels of 9 to 12 jurors. This one has no switch.

`inst/scripts/reproduce_publication.R` reruns the analyses with the
article’s settings on the study data. Because of these changes and of
bug fixes listed in `NEWS.md`, its outputs are not expected to match the
published figures exactly.

## Documentation

- Website: <https://adafede.github.io/sapid/>
- [Get started](https://adafede.github.io/sapid/vignettes/sapid.html),
  with notes on how to read the results
- [Sensory
  analysis](https://adafede.github.io/sapid/vignettes/articles/I-sensory.html)
  and [chemistry and
  correlations](https://adafede.github.io/sapid/vignettes/articles/II-correlations.html)
- [CONTRIBUTING.md](CONTRIBUTING.md)

## Citations

If you use `sapid`, please cite the article, and the tools and database
versions your analysis relied on:

### SAPID

- Article: <https://doi.org/10.1016/j.crfs.2025.101043>

### mzmine

- <https://doi.org/10.1038/s41587-023-01690-2>

### SIRIUS

- General: <https://doi.org/10.1038/s41592-019-0344-8>
- *CSI:FingerId*: <https://doi.org/10.1073/pnas.1509788112>
- *ZODIAC*: <https://doi.org/10.1038/s42256-020-00234-6>
- *CANOPUS*: <https://doi.org/10.1038/s41587-020-0740-8>
- *COSMIC*: <https://doi.org/10.1038/s41587-021-01045-9>

### LOTUS

- General: <https://doi.org/10.7554/eLife.70780>
- Dataset record (cite the version used):
  <https://doi.org/10.5281/zenodo.5794106>

### ISDB

- General: <https://doi.org/10.1021/acs.analchem.5b04804>
- Dataset record (cite the version used):
  <https://doi.org/10.5281/zenodo.5607185>

### TIMA

- General: <https://doi.org/10.3389/fpls.2019.01329>
- Dataset record (cite the version used):
  <https://doi.org/10.5281/zenodo.5797920>

### Others

- NPClassifier: <https://doi.org/10.1021/acs.jnatprod.1c00399>

## Software credits

| Package | Version | Citation |
|:---|:---|:---|
| AlpsNMR | 4.16.0 | Madrid-Gambin et al. (2020) |
| base | 4.6.2 | R Core Team (2026) |
| BiocManager | 1.30.28 | Morgan and Ramos (2026) |
| BiocParallel | 1.48.1 | Wang et al. (2026) |
| BiocVersion | 3.24.0 | Morgan (2026) |
| cascade | 0.0.0.9003 | Rutz and Wolfender (2023); Rutz (2026a) |
| data.table | 1.18.6.1 | Barrett et al. (2026) |
| dendextend | 1.19.1 | Galili (2015) |
| FactoMineR | 2.18 | Lê et al. (2008) |
| ggpubr | 1.0.0 | Kassambara (2026) |
| ggraph | 2.2.2 | Pedersen (2025) |
| ggrepel | 0.9.8 | Slowikowski (2026) |
| igraph | 2.3.4 | Csárdi and Nepusz (2006); Antonov et al. (2023); Csárdi et al. (2026) |
| knitr | 1.52 | Xie (2014); Xie (2015); Xie (2026) |
| MassSpecWavelet | 1.80.0 | Du et al. (2006) |
| rmarkdown | 2.33 | Xie et al. (2018); Xie et al. (2020); Allaire et al. (2026) |
| sapid | 0.0.0.9002 | Rutz et al. (2025); Rutz (2026b) |
| SensoMineR | 1.28 | Husson et al. (2025) |
| speaq | 2.7.0 | Beirnaert et al. (2022) |
| tidyverse | 2.0.0 | Wickham et al. (2019) |
| tinytest | 1.4.3 | <span class="nocase">van der Loo</span> (2020) |
| treemapify | 2.6.1 | Wilkins (2026) |
| withr | 3.0.3 | Hester et al. (2026) |

<div id="refs" class="references csl-bib-body hanging-indent">

<div id="ref-rmarkdown2026" class="csl-entry">

Allaire, JJ, Yihui Xie, Christophe Dervieux, et al. 2026.
*<span class="nocase">rmarkdown</span>: Dynamic Documents for r*.
<https://github.com/rstudio/rmarkdown>.

</div>

<div id="ref-igraph2023" class="csl-entry">

Antonov, Michael, Gábor Csárdi, Szabolcs Horvát, et al. 2023. “Igraph
Enables Fast and Robust Network Analysis across Programming Languages.”
*arXiv Preprint arXiv:2311.10260*, ahead of print.
<https://doi.org/10.48550/arXiv.2311.10260>.

</div>

<div id="ref-datatable" class="csl-entry">

Barrett, Tyson, Matt Dowle, Arun Srinivasan, et al. 2026.
*<span class="nocase">data.table</span>: Extension of
“<span class="nocase">data.frame</span>”*. <https://r-datatable.com>.

</div>

<div id="ref-speaq" class="csl-entry">

Beirnaert, Charlie, Trung Nghia Vu, Pieter Meysman, Kris Laukens, and
Dirk Valkenborg. 2022. *<span class="nocase">speaq</span>: Tools for
Nuclear Magnetic Resonance (NMR) Spectra Alignment, Peak Based
Processing, Quantitative Analysis and Visualizations*.

</div>

<div id="ref-igraph2006" class="csl-entry">

Csárdi, Gábor, and Tamás Nepusz. 2006. “The Igraph Software Package for
Complex Network Research.” *InterJournal* Complex Systems: 1695.
<https://igraph.org>.

</div>

<div id="ref-igraph2026" class="csl-entry">

Csárdi, Gábor, Tamás Nepusz, Vincent Traag, et al. 2026.
*<span class="nocase">igraph</span>: Network Analysis and Visualization
in r*. <https://doi.org/10.5281/zenodo.7682609>.

</div>

<div id="ref-MassSpecWavelet" class="csl-entry">

Du, Pan, Warren A. Kibbe, and Simon M. Lin. 2006. “Improved Peak
Detection in Mass Spectrum by Incorporating Continuous Wavelet
Transform-Based Pattern Matching.” *Bioinformatics* 22 (17): 2059–65.
<https://doi.org/10.1093/bioinformatics/btl355>.

</div>

<div id="ref-dendextend" class="csl-entry">

Galili, Tal. 2015. “<span class="nocase">dendextend</span>: An r Package
for Visualizing, Adjusting, and Comparing Trees of Hierarchical
Clustering.” *Bioinformatics*, ahead of print.
<https://doi.org/10.1093/bioinformatics/btv428>.

</div>

<div id="ref-withr" class="csl-entry">

Hester, Jim, Lionel Henry, Kirill Müller, Kevin Ushey, Hadley Wickham,
and Winston Chang. 2026. *<span class="nocase">withr</span>: Run Code
“With” Temporarily Modified Global State*. <https://withr.r-lib.org>.

</div>

<div id="ref-SensoMineR" class="csl-entry">

Husson, Francois, Sebastien Le, and Marine Cadoret. 2025. *SensoMineR:
Sensory Data Analysis*. <http://sensominer.free.fr>.

</div>

<div id="ref-ggpubr" class="csl-entry">

Kassambara, Alboukadel. 2026. *<span class="nocase">ggpubr</span>:
“<span class="nocase">ggplot2</span>” Based Publication Ready Plots*.
<https://CRAN.R-project.org/package=ggpubr>.

</div>

<div id="ref-FactoMineR" class="csl-entry">

Lê, Sébastien, Julie Josse, and François Husson. 2008. “FactoMineR: A
Package for Multivariate Analysis.” *Journal of Statistical Software* 25
(1): 1–18. <https://doi.org/10.18637/jss.v025.i01>.

</div>

<div id="ref-AlpsNMR" class="csl-entry">

Madrid-Gambin, Francisco, Oller-Moreno, et al. 2020. “AlpsNMR: An r
Package for Signal Processing of Fully Untargeted NMR-Based
Metabolomics.” *Bioinformatics*, ahead of print, January.
<https://doi.org/10.1093/bioinformatics/btaa022>.

</div>

<div id="ref-BiocVersion" class="csl-entry">

Morgan, Martin. 2026. *BiocVersion: Set the Appropriate Version of
Bioconductor Packages*. <https://doi.org/10.18129/B9.bioc.BiocVersion>.

</div>

<div id="ref-BiocManager" class="csl-entry">

Morgan, Martin, and Marcel Ramos. 2026. *BiocManager: Access the
Bioconductor Project Package Repository*.
<https://bioconductor.github.io/BiocManager/>.

</div>

<div id="ref-ggraph" class="csl-entry">

Pedersen, Thomas Lin. 2025. *<span class="nocase">ggraph</span>: An
Implementation of Grammar of Graphics for Graphs and Networks*.
<https://ggraph.data-imaginist.com>.

</div>

<div id="ref-base" class="csl-entry">

R Core Team. 2026. *R: A Language and Environment for Statistical
Computing*. R Foundation for Statistical Computing.
<https://doi.org/10.32614/R.manuals>.

</div>

<div id="ref-cascade2026" class="csl-entry">

Rutz, Adriano. 2026a. *<span class="nocase">cascade</span>:
Contextualizing Untargeted Annotation with Semi-Quantitative Charged
Aerosol Detection for Pertinent Characterization of Natural Extracts*.

</div>

<div id="ref-sapid2026" class="csl-entry">

Rutz, Adriano. 2026b. *<span class="nocase">sapid</span>: A Strategy to
Analyze Plant Extracts Taste in Depth*.

</div>

<div id="ref-sapid2025" class="csl-entry">

Rutz, Adriano, Pascale Deneulin, Ivano Tonutti, Benoit Bach, and
Jean-Luc Wolfender. 2025. “SAPID: A Strategy to Analyze Plant Extracts
Taste in Depth. Application to the Complex Taste of Swertia Chirayita
(Roxb.) h.karst.” *Current Research in Food Science*, ahead of print.
<https://doi.org/10.1016/j.crfs.2025.101043>.

</div>

<div id="ref-cascade2023" class="csl-entry">

Rutz, Adriano, and Jean-Luc Wolfender. 2023. “Automated Composition
Assessment of Natural Extracts: Untargeted Mass Spectrometry-Based
Metabolite Profiling Integrating Semiquantitative Detection.” *Journal
of Agricultural and Food Chemistry* 71 (46).
<https://doi.org/10.1021/acs.jafc.3c03099>.

</div>

<div id="ref-ggrepel" class="csl-entry">

Slowikowski, Kamil. 2026. *<span class="nocase">ggrepel</span>:
Automatically Position Non-Overlapping Text Labels with
“<span class="nocase">ggplot2</span>”*. <https://ggrepel.slowkow.com/>.

</div>

<div id="ref-tinytest" class="csl-entry">

<span class="nocase">van der Loo, MPJ</span>. 2020. “A Method for
Deriving Information from Running r Code.” *The R Journal* 13: 42–52.
<https://journal.r-project.org/articles/RJ-2021-056/>.

</div>

<div id="ref-BiocParallel" class="csl-entry">

Wang, Jiefei, Martin Morgan, Valerie Obenchain, Michel Lang, Ryan
Thompson, and Nitesh Turaga. 2026. *BiocParallel: Bioconductor
Facilities for Parallel Evaluation*.
<https://doi.org/10.18129/B9.bioc.BiocParallel>.

</div>

<div id="ref-tidyverse" class="csl-entry">

Wickham, Hadley, Mara Averick, Jennifer Bryan, et al. 2019. “Welcome to
the <span class="nocase">tidyverse</span>.” *Journal of Open Source
Software* 4 (43): 1686. <https://doi.org/10.21105/joss.01686>.

</div>

<div id="ref-treemapify" class="csl-entry">

Wilkins, David. 2026. *<span class="nocase">treemapify</span>: Draw
Treemaps in “<span class="nocase">ggplot2</span>”*.
<https://wilkox.org/treemapify/>.

</div>

<div id="ref-knitr2014" class="csl-entry">

Xie, Yihui. 2014. “<span class="nocase">knitr</span>: A Comprehensive
Tool for Reproducible Research in R.” In *Implementing Reproducible
Computational Research*, edited by Victoria Stodden, Friedrich Leisch,
and Roger D. Peng. Chapman; Hall/CRC.

</div>

<div id="ref-knitr2015" class="csl-entry">

Xie, Yihui. 2015. *Dynamic Documents with R and Knitr*. 2nd ed. Chapman;
Hall/CRC. <https://yihui.org/knitr/>.

</div>

<div id="ref-knitr2026" class="csl-entry">

Xie, Yihui. 2026. *<span class="nocase">knitr</span>: A General-Purpose
Package for Dynamic Report Generation in R*. <https://yihui.org/knitr/>.

</div>

<div id="ref-rmarkdown2018" class="csl-entry">

Xie, Yihui, J. J. Allaire, and Garrett Grolemund. 2018. *R Markdown: The
Definitive Guide*. Chapman; Hall/CRC.
<https://pkg.yihui.org/rmarkdown-book/>.

</div>

<div id="ref-rmarkdown2020" class="csl-entry">

Xie, Yihui, Christophe Dervieux, and Emily Riederer. 2020. *R Markdown
Cookbook*. Chapman; Hall/CRC.
<https://pkg.yihui.org/rmarkdown-cookbook/>.

</div>

</div>
