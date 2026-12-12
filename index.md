# Simulation Modelling of Crop Diseases Using a Susceptible-Exposed-Infectious-Removed (SEIR) Model

A fork of
[{cropsim}](https://github.com/r-forge/cropsim/tree/master/pkg/cropsim)
(Hijmans *et al.* 2009) designed to make using the EPIRICE model (Savary
*et al.* 2012) for rice diseases easier to use and to implement the
EPIWHEAT model in the same R package. This package provides easy to use
functions to fetch weather data from NASA POWER, via the
[{nasapower}](https://cran.r-project.org/package=nasapower) package
(Sparks 2018) and ERA5 reanalysis data (Hersbach *et al.* 2020) (built
in courtesy of Emerson Del Ponte) via
[Open-Meteo](https://open-meteo.com/en/docs/historical-weather-api) and
predict disease intensity of five rice and two wheat diseases using a
generic Susceptible-Exposed-Infectious-Removed (SEIR) model (Zadoks
1971) function,
[`seir()`](https://adamhsparks.codeberg.page/epicrop/reference/seir.md).

This package fully implements the EPIRICE model first published in
Savary *et al.* (2012), which introduces the model and uses it to model
global epidemics of rice diseases illustrating the risk of bacterial
blight, brown spot, leaf blast, sheath blight and rice tungro disease.
Additional models included for rice are adapted from Kim *et al.* (2015)
for rice sheath blight and leaf blast. The EPIWHEAT model first
published in Savary *et al.* (2015) that was used to model potential
epidemics of two wheat diseases, leaf rust and Septoria tritici blotch,
is also included in this package.

Both the modern
[`seir()`](https://adamhsparks.codeberg.page/epicrop/reference/seir.md)
implementation in {epicrop} and the legacy `SEIR()` implementation in
{cropsim} use a discrete-time SEIR framework with delayed transitions
between latent, infectious and removed compartments. The legacy
implementation calculates compartment sizes by summing historical
infection and transfer rates over sliding windows, whereas the modern
implementation uses differences between cumulative sums to calculate
these quantities more efficiently. Although these computational
approaches are mathematically equivalent when window boundaries are
identical, differences in window indexing, transition timing,
initialisation and weather-data handling can result in different
epidemic trajectories and area under the disease progress curve (AUDPC)
values.

The modern implementation also aligns the first simulation day with the
emergence date, whereas the original implementation begins on the day
preceding emergence. Care must therefore be taken to align calendar
dates, crop age, environmental inputs and disease onset when comparing
simulations between implementations.

Scripts are available in `inst` that benchmark and validate this version
against the original EPIRICE. As the original EPIWHEAT code is not
available, no such comparisons are possible. I have recreated this as
closely as possible to the original, while fixing minor bugs and
implementing more efficient routines. In benchmarking this iteration is
up to 57% faster in seasonal disease calculations than the original
EPIRICE. This varies by OS and hardware, but the gains should be notable
across large datasets, *e.g.*, several years of global data as in Savary
*et al.* 2012.

Users may also provide their own parameters to the generic
[`seir()`](https://adamhsparks.codeberg.page/epicrop/reference/seir.md)
function to simulate other crop diseases as long as the weather data
provided meet the model’s requirements.

# Quick start

{epicrop} is not yet on CRAN. You can install it this way.

\
[`install.packages`](https://rdrr.io/r/utils/install.packages.html)`(`\
`  ``"epicrop"``,`\
`  repos ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"https://adamhsparks.r-universe.dev"``, ``"https://cloud.r-project.org"``)`\
`)`

## Get weather data

First you need to provide weather data for the model; {epicrop} provides
the
[`get_wth()`](https://adamhsparks.codeberg.page/epicrop/reference/get_wth.md)
function to do this. You can fetch weather data for any place in the
world from either NASA POWER (the default, from 1984 onwards at
0.5-degree resolution) or ERA5 reanalysis (from 1940 onwards at about
0.25-degree resolution, roughly 25 km, via Open-Meteo) by providing the
longitude and latitude and dates or length of rice growing season as
shown below. Choose the source with the `source` argument, `"power"` or
`"era5"`. Both return the same format, ready for the disease models, but
they are different products: rainfall totals in particular will differ
between them.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`epicrop`](https://codeberg.org/adamhsparks/epicrop)`)`\
\
`# Fetch weather for year 2000 wet season for a 120 day rice variety at the IRRI`\
`# Zeigler Experiment Station for both weather sources`\
\
`sources`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"power"``, ``"era5"``)`\
\
`wth`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(`\
`  X ``=`` ``sources``,`\
`  FUN ``=`` ``get_wth``,`\
`  lonlat ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``121.25562``, ``14.6774``)``,`\
`  dates ``=`` ``"2000-07-01"``,`\
`  duration ``=`` ``120`\
`)`\
\
[`names`](https://rdrr.io/r/base/names.html)`(``wth``)`` ``<-`` ``sources`\
\
`wth`\
`#> $power`\
`#> Key: <YYYYMMDD>`\
`#>        YYYYMMDD   DOY  TEMP  TMIN  TMAX  RHUM  RAIN     LAT      LON`\
`#>          <IDat> <int> <num> <num> <num> <num> <num>   <num>    <num>`\
`#>   1: 2000-07-01   183 25.29 23.86 27.78 92.20 23.12 14.6774 121.2556`\
`#>   2: 2000-07-02   184 26.13 23.54 29.90 86.01 17.34 14.6774 121.2556`\
`#>   3: 2000-07-03   185 25.50 24.28 27.23 94.16 29.08 14.6774 121.2556`\
`#>   4: 2000-07-04   186 25.81 24.50 27.56 92.42 13.01 14.6774 121.2556`\
`#>   5: 2000-07-05   187 25.97 25.13 27.40 92.34 32.20 14.6774 121.2556`\
`#>  ---                                                                `\
`#> 116: 2000-10-24   298 25.81 23.54 29.72 87.65  2.76 14.6774 121.2556`\
`#> 117: 2000-10-25   299 25.82 23.44 29.54 89.76 12.04 14.6774 121.2556`\
`#> 118: 2000-10-26   300 25.44 24.14 26.99 94.93 13.03 14.6774 121.2556`\
`#> 119: 2000-10-27   301 25.74 24.54 27.69 91.43 11.54 14.6774 121.2556`\
`#> 120: 2000-10-28   302 25.44 24.72 26.62 91.90 74.20 14.6774 121.2556`\
`#> `\
`#> $era5`\
`#> Key: <YYYYMMDD>`\
`#>        YYYYMMDD   DOY     TEMP  TMIN  TMAX     RHUM  RAIN   LAT    LON`\
`#>          <IDat> <int>    <num> <num> <num>    <num> <num> <num>  <num>`\
`#>   1: 2000-07-01   183 25.43750  23.3  29.0 91.95833  28.8 14.75 121.25`\
`#>   2: 2000-07-02   184 24.85000  21.9  28.0 92.45833  27.9 14.75 121.25`\
`#>   3: 2000-07-03   185 23.87083  23.1  25.6 94.91667  43.3 14.75 121.25`\
`#>   4: 2000-07-04   186 23.41250  22.9  24.0 97.29167  96.0 14.75 121.25`\
`#>   5: 2000-07-05   187 24.05833  23.3  24.9 97.04167  86.9 14.75 121.25`\
`#>  ---                                                                  `\
`#> 116: 2000-10-24   298 26.96667  23.3  30.8 82.62500   0.1 14.75 121.25`\
`#> 117: 2000-10-25   299 26.63750  23.1  30.9 83.45833   1.0 14.75 121.25`\
`#> 118: 2000-10-26   300 26.04583  23.8  28.6 86.62500   5.7 14.75 121.25`\
`#> 119: 2000-10-27   301 26.26250  23.9  28.6 87.37500   2.8 14.75 121.25`\
`#> 120: 2000-10-28   302 24.11250  23.2  25.1 93.95833 162.6 14.75 121.25`

## Modelling bacterial blight disease intensity

Once you have the weather data, run the model for any of the five rice
diseases by providing the emergence or crop establishment date for
transplanted rice.

\
`bb_sim`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``X ``=`` ``wth``, FUN ``=`` ``bacterial_blight``, emergence ``=`` ``"2000-07-01"``)`\
\
`bb_sim`\
`#> $power`\
`#>      simday      dates    sites   latent infectious  removed    senesced  rateinf  rlex`\
`#>       <int>     <IDat>    <num>    <num>      <num>    <num>       <num>    <num> <num>`\
`#>   1:      1 2000-07-01 108.6875 0.000000     0.0000    0.000    1.000000 0.000000     0`\
`#>   2:      2 2000-07-02 118.1002 0.000000     0.0000    0.000    2.086875 0.000000     0`\
`#>   3:      3 2000-07-03 128.2934 0.000000     0.0000    0.000    3.267877 0.000000     0`\
`#>   4:      4 2000-07-04 139.3254 0.000000     0.0000    0.000    4.550811 0.000000     0`\
`#>   5:      5 2000-07-05 151.2581 0.000000     0.0000    0.000    5.944065 0.000000     0`\
`#>  ---                                                                                   `\
`#> 116:    116 2000-10-24 886.2470 8.445607   392.0251 1556.606 1351.701645 0.000000     0`\
`#> 117:    117 2000-10-25 884.6720 6.475471   357.0856 1596.106 1360.564116 2.590846     0`\
`#> 118:    118 2000-10-26 883.1872 5.061510   323.6760 1633.401 1369.410835 2.470663     0`\
`#> 119:    119 2000-10-27 882.0388 7.166880   291.3008 1665.776 1378.242707 2.105370     0`\
`#> 120:    120 2000-10-28 881.0205 9.114530   258.9240 1698.153 1387.063095 1.947650     0`\
`#>      rtransfer rremoved   rgrowth rsenesced diseased intensity     lat      lon`\
`#>          <num>    <num>     <num>     <num>    <num>     <num>   <num>    <num>`\
`#>   1:  0.000000  0.00000  9.687500  1.000000    0.000 0.0000000 14.6774 121.2556`\
`#>   2:  0.000000  0.00000 10.499595  1.086875    0.000 0.0000000 14.6774 121.2556`\
`#>   3:  0.000000  0.00000 11.374158  1.181002    0.000 0.0000000 14.6774 121.2556`\
`#>   4:  0.000000  0.00000 12.314988  1.282934    0.000 0.0000000 14.6774 121.2556`\
`#>   5:  0.000000  0.00000 13.325931  1.393254    0.000 0.0000000 14.6774 121.2556`\
`#>  ---                                                                           `\
`#> 116:  4.368365 43.32978  9.895462  8.852036 1957.077 0.3112343 14.6774 121.2556`\
`#> 117:  4.560982 39.50046  9.878229  8.862470 1959.668 0.2912606 14.6774 121.2556`\
`#> 118:  3.884625 37.29427  9.832591  8.846720 1962.138 0.2712524 14.6774 121.2556`\
`#> 119:  0.000000 32.37513  9.788879  8.831872 1964.244 0.2528302 14.6774 121.2556`\
`#> 120:  0.000000 32.37680  9.749772  8.820388 1966.191 0.2332679 14.6774 121.2556`\
`#> `\
`#> $era5`\
`#>      simday      dates    sites                  latent infectious  removed    senesced`\
`#>       <int>     <IDat>    <num>                   <num>      <num>    <num>       <num>`\
`#>   1:      1 2000-07-01 108.6875  0.00000000000000000000     0.0000    0.000    1.000000`\
`#>   2:      2 2000-07-02 118.1002  0.00000000000000000000     0.0000    0.000    2.086875`\
`#>   3:      3 2000-07-03 128.2934  0.00000000000000000000     0.0000    0.000    3.267877`\
`#>   4:      4 2000-07-04 139.3254  0.00000000000000000000     0.0000    0.000    4.550811`\
`#>   5:      5 2000-07-05 151.2581  0.00000000000000000000     0.0000    0.000    5.944065`\
`#>  ---                                                                                   `\
`#> 116:    116 2000-10-24 938.4046  1.73399424778557564863   155.2769 1725.467 1206.904062`\
`#> 117:    117 2000-10-25 940.1382 -0.00000000000007394085   157.0109 1725.467 1216.288108`\
`#> 118:    118 2000-10-26 940.3926  1.43149176130200794788   157.0109 1725.467 1225.689491`\
`#> 119:    119 2000-10-27 942.0294  1.43149176130200794788   157.0109 1725.467 1235.093417`\
`#> 120:    120 2000-10-28 942.3494  2.70296467477507462718   135.4198 1747.058 1244.513711`\
`#>       rateinf  rlex rtransfer rremoved  rgrowth rsenesced diseased intensity   lat    lon`\
`#>         <num> <num>     <num>    <num>    <num>     <num>    <num>     <num> <num>  <num>`\
`#>   1: 0.000000     0  0.000000   0.0000  9.68750  1.000000    0.000 0.0000000 14.75 121.25`\
`#>   2: 0.000000     0  0.000000   0.0000 10.49959  1.086875    0.000 0.0000000 14.75 121.25`\
`#>   3: 0.000000     0  0.000000   0.0000 11.37416  1.181002    0.000 0.0000000 14.75 121.25`\
`#>   4: 0.000000     0  0.000000   0.0000 12.31499  1.282934    0.000 0.0000000 14.75 121.25`\
`#>   5: 0.000000     0  0.000000   0.0000 13.32593  1.393254    0.000 0.0000000 14.75 121.25`\
`#>  ---                                                                                     `\
`#> 116: 0.000000     0  2.048432   0.0000 11.14873  9.366221 1882.478 0.1433345 14.75 121.25`\
`#> 117: 0.000000     0  1.733994   0.0000 11.11767  9.384046 1882.478 0.1431080 14.75 121.25`\
`#> 118: 1.431492     0  0.000000   0.0000 11.08728  9.401382 1883.910 0.1441912 14.75 121.25`\
`#> 119: 0.000000     0  0.000000   0.0000 11.04073  9.403926 1883.910 0.1439767 14.75 121.25`\
`#> 120: 1.271473     0  0.000000  21.5911 11.01177  9.420294 1885.181 0.1278355 14.75 121.25`

Lastly, you can visualise the result of the model run.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`\
`#> Need help getting started? Try the R Graphics Cookbook: https://r-graphics.org`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`data.table`](https://r-datatable.com)`)`\
`#> data.table 1.18.6.1 using 5 threads (see ?getDTthreads).`\
`#> Latest news: r-datatable.com`\
`#> `\
`#> Attaching package: 'data.table'`\
`#> The following object is masked from 'package:base':`\
`#> `\
`#>     %notin%`\
\
`# use rbindlist from {data.table} to create a single df for plotting`\
`bb_sim`` ``<-`` `[`rbindlist`](https://rdrr.io/pkg/data.table/man/rbindlist.html)`(``bb_sim``, idcol ``=`` ``"source"``)`\
\
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)`(`\
`  data ``=`` ``bb_sim``,`\
`  `[`aes`](https://ggplot2.tidyverse.org/reference/aes.html)`(`\
`    x ``=`` ``dates``,`\
`    y ``=`` ``intensity``,`\
`    colour ``=`` ``source`\
`  ``)`\
`)`` ``+`\
`  `[`labs`](https://ggplot2.tidyverse.org/reference/labs.html)`(`\
`    y ``=`` ``"Intensity"``,`\
`    x ``=`` ``"Date"`\
`  ``)`` ``+`\
`  `[`geom_line`](https://ggplot2.tidyverse.org/reference/geom_path.html)`(``)`` ``+`\
`  `[`geom_point`](https://ggplot2.tidyverse.org/reference/geom_point.html)`(``)`` ``+`\
`  `[`theme_classic`](https://ggplot2.tidyverse.org/reference/ggtheme.html)`(``)`

![Bacterial blight disease progress over time. Results for wet season
year 2000 at IRRI Zeigler Experiment Station shown. Weather data used to
run the model were obtained from the NASA Langley Research Center POWER
Project funded through the NASA Earth Science Directorate Applied
Science Program, and from the Copernicus Climate Change Service (C3S):
ERA5 hourly data on single levels from 1940 to present, Climate Data
Store (CDS), DOI: 10.24381/cds.adbb2d47, accessed via Open-Meteo
(Accessed on 2026-12-12). Zippenfenig, P. (2023) Open-Meteo.com Weather
API. Zenodo. doi:
10.5281/ZENODO.7970649.](reference/figures/README-plot-1.png)

Bacterial blight disease progress over time. Results for wet season year
2000 at IRRI Zeigler Experiment Station shown. Weather data used to run
the model were obtained from the NASA Langley Research Center POWER
Project funded through the NASA Earth Science Directorate Applied
Science Program, and from the Copernicus Climate Change Service (C3S):
ERA5 hourly data on single levels from 1940 to present, Climate Data
Store (CDS), DOI: 10.24381/cds.adbb2d47, accessed via Open-Meteo
(Accessed on 2026-12-12). Zippenfenig, P. (2023) Open-Meteo.com Weather
API. Zenodo. doi: 10.5281/ZENODO.7970649.

# Meta

- Please [report any issues or
  bugs](https://codeberg.org/adamhsparks/epicrop/issues).

- License: GPL-3

- To cite {epicrop}, please use the output from
  `citation(package = "epicrop")`.

## Code Coverage

    #> epicrop Coverage: 95.91%
    #> R/interpolation.R: 80.58%
    #> R/validation.R: 86.96%
    #> R/format_wth.R: 91.94%
    #> R/get_wth.R: 93.66%
    #> R/seir-core.R: 94.40%
    #> R/seir.R: 97.01%
    #> R/leaf_wetness.R: 97.35%
    #> R/audpc.R: 97.50%
    #> R/run_epicrop_model.R: 99.07%
    #> R/build_epicrop_emergence.R: 100.00%
    #> R/disease_models.R: 100.00%
    #> R/epi_get_params.R: 100.00%
    #> R/get_epicrop_weather_list.R: 100.00%

## Code of Conduct

Please note that the {epicrop} project is released with a [Contributor
Code of
Conduct](https://codeberg.org/adamhsparks/epicrop/src/branch/main/CODE_OF_CONDUCT.md).
By contributing to this project, you agree to abide by its terms.

## Other Implementations in R

- The EPIRICE model was originally written in R as a part of the
  [{cropsim}](https://github.com/r-forge/cropsim/tree/master/pkg/cropsim)
  package (Hijmans *et al.* 2009).

- The EPIRICE model is also available from CRAN in the
  [{ZeBook}](https://cran.r-project.org/package=ZeBook) package (Brun
  *et al.* 2018) to accompany, “Working with dynamic crop models:
  methods, tools and examples for agriculture and environment” (Wallach
  *et al.* 2018).

- The modified version used by Kim *et al.* (2015) is available from
  Figshare, <https://doi.org/10.6084/m9.figshare.1515055>.

# References

François Brun, David Makowski, Daniel Wallach, and James W Jones.
(2018). *ZeBook: Working with Dynamic Models for Agriculture and
Environment*. DOI:
[10.32614/CRAN.package.ZeBook](https://doi.org/10.32614/CRAN.package.ZeBook)
R package version 1.1, <https://CRAN.R-project.org/package=ZeBook>.

Hans Hersbach, Bill Bell, Paul Berrisford, Shoji Hirahara, András
Horányi, Joaquín Muñoz-Sabater, Julien Nicolas, Carole Peubey, Raluca
Radu, Dinand Schepers, Adrian Simmons, Cornel Soci, Saleh Abdalla,
Xavier Abellan, Gianpaolo Balsamo, Peter Bechtold, Gionata Biavati, Jean
Bidlot, Massimo Bonavita, Giovanna De Chiara, Per Dahlgren, Dick Dee,
Michail Diamantakis, Rossana Dragani, Johannes Flemming, Richard Forbes,
Manuel Fuentes, Alan Geer, Leopold Haimberger, Sean Healy, Robin J.
Hogan, Elías Hólm, Marta Janisková, Sarah Keeley, Patrick Laloyaux,
Philippe Lopez, Cristina Lupu, Gabor Radnoti, Patricia de Rosnay, Iryna
Rozum, Freja Vamborg, Sebastien Villaume, and Jean-Noël Thépaut. (2020).
The ERA5 global reanalysis. *Quarterly Journal of the Royal
Meteorological Society*, 146(730): 1999-2049. DOI:
[10.1002/qj.3803](https://doi.org/10.1002/qj.3803).

Robert J Hijmans, Serge Savary, Rene Pangga and Jorrel Aunario.
*cropsim*. (2009). Simulation modeling of crops and their diseases. R
package version 0.2-6.

Kwang-Hyung Kim, Jaepil Cho, Yong Hwan Lee, and Woo-Seop Lee. (2015).
Predicting potential epidemics of rice leaf blast and sheath blight in
South Korea. *Agricultural and Forest Meteorology*, 203: 191-207. DOI:
[10.1016/j.agrformet.2015.01.011](https://doi.org/10.1016/j.agrformet.2015.01.011)

Serge Savary, Andrew Nelson, Laetitia Willocquet, Ireneo Pangga and
Jorrel Aunario. (2012). Modeling and mapping potential epidemics of rice
diseases globally. *Crop Protection*, Volume 34, Pages 6-17, ISSN
0261-2194 DOI:
[10.1016/j.cropro.2011.11.009](https://doi.org/10.1016/j.cropro.2011.11.009).

Serge Savary, Stacia Stetkiewicz, François Brun, and Laetitia
Willocquet. (2015). Modelling and Mapping Potential Epidemics of Wheat
Diseases-Examples on Leaf Rust and Septoria Tritici Blotch Using
EPIWHEAT. *European Journal of Plant Pathology* 142, no. 4:771–90. DOI:
[10.1007/s10658-015-0650-7](https://doi.org/10.1007/s10658-015-0650-7).

Adam Sparks. (2018). nasapower: A NASA POWER Global Meteorology, Surface
Solar Energy and Climatology Data Client for R. *Journal of Open Source
Software*, 3(30), 1035, DOI:
[10.21105/joss.01035](https://doi.org/10.21105/joss.01035).

Daniel Wallach, David Makowski, James W Jones, and François Brun.
(2018). *Working with dynamic crop models: methods, tools and examples
for agriculture and environment*. Academic Press. DOI:
[10.1016/C2016-0-01552-8](https://doi.org/10.1016/C2016-0-01552-8).

Jan C Zadoks. (1971). Systems Analysis and the Dynamics of Epidemics.
*Phytopathology* 61:600. DOI:
[10.1094/Phyto-61-600](https://doi.org/10.1094/Phyto-61-600).

Patrick Zippenfenig. (2023). Open-Meteo.com Weather API. Zenodo. doi:
[10.5281/ZENODO.7970649](https://doi.org/10.5281/ZENODO.7970649).
