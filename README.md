
# photobiologyPlants <img src="man/figures/logo.png" align="right" width="120" />

<!-- badges: start -->

[![CRAN
version](https://www.r-pkg.org/badges/version-last-release/photobiologyPlants)](https://cran.r-project.org/package=photobiologyPlants)
[![cran
checks](https://badges.cranchecks.info/worst/photobiologyPlants.svg)](https://cran.r-project.org/web/checks/check_results_photobiologyPlants.html)
[![R Universe
vwersion](https://aphalo.r-universe.dev/badges/photobiologyPlants)](https://aphalo.r-universe.dev/photobiologyPlants)
[![R-CMD-check](https://github.com/aphalo/photobiologyPlants/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/aphalo/photobiologyPlants/actions/workflows/R-CMD-check.yaml)
[![Documentation](https://img.shields.io/badge/documentation-photobiologyPlants-informational.svg)](https://docs.r4photobiology.info/photobiologyPlants/)
[![doi](https://img.shields.io/badge/doi-10.32614/CRAN.package.photobiologyPlants-blue.svg)](https://doi.org/10.32614/CRAN.package.photobiologyPlants)
<!-- badges: end -->

Package ‘**photobiologyPlants**’ provides functions for quantifying
visible (‘VIS’), near infra-red (‘NIR’) and ultraviolet (‘UV’) radiation
in relation to their effects on plants:

- action spectra for net photosynthesis,
- absorbance spectra and/or optical cross sections for the plant
  photoreceptors in families ‘phytochromes’, ‘cryptochromes’, ‘zeitlupe
  proteins’, ‘phototropins’ and ‘UVR8s’,
- absorbance spectra for plants’ “mass pigments”, including
  chlorophylls, carotenoids, flavonoids and some other metabolites,
- data sets on the spectral optical properties of plant organs,
  including whole-leaf reflectance, absorptance, transmittance and
  fluorescence spectra.
- functions related to the water and energy balance of plants, including
  for the computation of reference evapotranspiration (ET) using
  multiple definitions or standards. *Earlier in ‘photobiology’ (\<
  0.12.0), now in ‘photobiologyPlants’ (\>= 0.6.0)*.
- functions for unit and base of expression conversiosn for water vapour
  in air as well as for stomatal conductance. *Earlier in ‘photobiology’
  (\< 0.12.0), now in ‘photobiologyPlants’ (\>= 0.6.0)*.

All data are derived from and computations based on the scientific
literature. Please, see the help pages for the different data sets and
functions for details about the primary sources.

The data in this package are stored in objects of classes defined in
package
[‘**photobiology**’](https://docs.r4photobiology.info/photobiology)
which are mostly backwards compatible with data frames but include
metadata as attributes.

This package is part of a suite of R packages for photobiological
calculations described at the
[r4photobiology](https://www.r4photobiology.info) web site. Packages
[‘**photobiologySun**’](https://docs.r4photobiology.info/photobiologySun),
[‘**photobiologyLamps**’](https://docs.r4photobiology.info/photobiologyLamps),
and
[‘**photobiologyLEDs**’](https://docs.r4photobiology.info/photobiologyLEDs)
provide spectral irradiance data in a compatible format, while
[‘**photobiologyFilters**’](https://docs.r4photobiology.info/photobiologyFilters)
provides spectral data for optical properties of materials, including
optical filters. In relation to photoperiodic responses of plants,
[‘**SunCalcMeeus**’](https://docs.r4photobiology.info/SunCalcMeeus)
provides functions for astronomical computations, including day- and
night lengths and solar angles.

## Examples

``` r
library(photobiologyPlants)
eval_plots <- requireNamespace("ggspectra", quietly = TRUE)
if (eval_plots) {
  library(ggspectra)
  set_theme(theme_bw() + theme(legend.position = "top"))
}
```

Spectral data are stored in R objects of classes defined in package
‘photobiology’.

``` r
class(McCree_photosynthesis.mspct$oats)
#> [1] "response_spct" "generic_spct"  "tbl_df"        "tbl"          
#> [5] "data.frame"
```

Objects contain metadata that can be queried. The `comment` attribute
commonly used in R.

``` r
comment(McCree_photosynthesis.mspct$oats) |> strwrap()
#> [1] "One of the 'classical' action spectra of photosynthesis from K. J."
#> [2] "McCree (1972): Avena sativa L. var. Coronado leaf sections."
```

And also other attributes defined in package ‘photobiology’.

``` r
what_measured(McCree_photosynthesis.mspct$oats) |> strwrap()
#> [1] "Action spectrum of net CO2 uptake in Avena sativa L. var. Coronado"
#> [2] "(McCree 1972)."
how_measured(McCree_photosynthesis.mspct$oats) |> strwrap()
#> [1] "Net CO2 uptake measured on detached leaf sections after about 2 to 10"
#> [2] "minutes equilibration time at each wavelength"
is_normalised(McCree_photosynthesis.mspct$oats)
#> [1] TRUE
```

Functions defined in package
[‘**ggspectra**’](https://docs.r4photobiology.info/ggspectra) make
plotting easy. For example, to plot action spectra of photosynthesis we
can use:

``` r
autoplot(McCree_photosynthesis.mspct, facets = 1,
         unit.out = "photon", geom = c("spct", "line"))
```

![](man/figures/README-unnamed-chunk-4-1.png)<!-- -->

The *in-vitro* absorbance spectrum of chlorophyll-*a* in dimethyl-ether
(DME) can be plotted with:

``` r
autoplot(chlorophylls.mspct$Chl_a_DME, 
         plot.qty = "absorbance", geom = c("spct", "line"))
```

![](man/figures/README-unnamed-chunk-5-1.png)<!-- -->

The *in-vivo* absorptance, reflectance and transmittance spectra of a
leaf of *Solidago altissima* can be plotted with:

``` r
autoplot(Solidago_altissima.mspct$upper_adax, norm = FALSE)
```

![](man/figures/README-unnamed-chunk-6-1.png)<!-- -->

We can calculate the R:FR photon ratio of a light-source or irradiance
spectrum, in this case the solar spectrum at ground level measured on at
a specific location and time, included in package ‘photobiology’.

``` r
R_FR(sun.spct)
#> R:FR[q:q] 
#>  1.242474 
#> attr(,"radiation.unit")
#> [1] "q:q ratio"
```

We can estimate the photo-equilibrium of phytochrome exposed *in vitro*
to the same spectrum.

``` r
Pfr_Ptot(sun.spct)
#> [1] 0.68341
```

We can estimate the photo-conversion rate of phytochrome exposed *in
vitro* to the same spectrum.

``` r
Phy_photoconversion(sun.spct, value.returned = "all")
#> $k1
#> [1] 0.1003184
#> 
#> $k2
#> [1] 0.04647252
#> 
#> $nu
#> [1] 0.1467909
```

## Installation

Installation of the most recent released version from CRAN (source and
binaries available):

``` r
install.packages("photobiologyLamps")
```

Installation of the current unstable version from R-Universe CRAN-like
repository (source and binaries available):

``` r
install.packages('photobiologySun', 
                 repos = c('https://aphalo.r-universe.dev', 
                           'https://cloud.r-project.org'))
```

Installation of the current unstable version from GitHub (only source
available):

``` r
# install.packages("remotes")
remotes::install_github("aphalo/photobiologylamps")
```

## Documentation

HTML documentation is available at
(<https://docs.r4photobiology.info/photobiologyPlants/>), including the
*User Guide*.

News on updates to the different packages of the ‘r4photobiology’ suite
are regularly posted at (<https://www.r4photobiology.info/>).

Two articles introduce the basic ideas behind the design of the suite
and describe its use: Aphalo P. J. (2015)
(<https://doi.org/10.19232/uv4pb.2015.1.14>) and Aphalo P. J. (2016)
(<https://doi.org/10.19232/uv4pb.2016.1.15>).

A book is under preparation, and the draft is currently available at
(<https://leanpub.com/r4photobiology/>).

A handbook written before the suite was developed contains useful
information on the quantification and manipulation of ultraviolet and
visible radiation: Aphalo, P. J., Albert, A., Björn, L. O., McLeod, A.
R., Robson, T. M., & Rosenqvist, E. (Eds.) (2012) Beyond the Visible: A
handbook of best practice in plant UV photobiology (1st ed., p. xxx +
174). Helsinki: University of Helsinki, Department of Biosciences,
Division of Plant Biology. ISBN 978-952-10-8363-1 (PDF),
978-952-10-8362-4 (paperback). PDF file available from
(<https://hdl.handle.net/10138/37558>).

## Contributing

Pull requests, bug reports, and feature requests are welcome at
(<https://github.com/aphalo/photobiologyPlants>).

## Citation

If you use this package to produce scientific or commercial
publications, please cite according to:

``` r
citation("photobiologyPlants")
#> To cite package ‘photobiologyPlants’ in publications use:
#> 
#>   Aphalo, Pedro J. (2015) The r4photobiology suite. UV4Plants Bulletin,
#>   2015:1, 21-29. DOI:10.19232/uv4pb.2015.1.14
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Article{,
#>     author = {Pedro J. Aphalo},
#>     title = {The r4photobiology suite},
#>     journal = {UV4Plants Bulletin},
#>     volume = {2015},
#>     number = {1},
#>     pages = {21-29},
#>     year = {2015},
#>     doi = {10.19232/uv4pb.2015.1.14},
#>   }
```

## License

© 2015-2026 Pedro J. Aphalo (<pedro.aphalo@helsinki.fi>). Released under
the GPL, version 2 or greater. This software carries no warranty of any
kind.
