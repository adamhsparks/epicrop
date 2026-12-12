# epicrop: SEIR Simulation Modelling of Crop Diseases

Simulates crop disease epidemics using a generic
Susceptible-Exposed-Infectious-Removed ('SEIR') model. Zadoks (1971)
[doi:10.1094/Phyto-61-600](https://doi.org/10.1094/Phyto-61-600) first
described this model for plant disease epidemiology. Savary et al.
(2012)
[doi:10.1016/j.cropro.2011.11.009](https://doi.org/10.1016/j.cropro.2011.11.009)
later implemented it in the 'EPIRICE' rice-disease epidemic model and
described its development, use, and results from simulations of
unmanaged epidemics of five major rice diseases: bacterial blight, brown
spot, leaf blast, sheath blight, and tungro. The package includes
functions to simulate these rice diseases, as well as a generic SEIR
function that can be parameterised for other pathosystems, as
demonstrated by Savary et al. (2012) and Kim et al. (2015)
[doi:10.1016/j.agrformet.2015.01.011](https://doi.org/10.1016/j.agrformet.2015.01.011)
. It also includes functions from 'EPIWHEAT', a wheat-disease epidemic
model, for two wheat diseases, brown (leaf) rust and Septoria tritici
blotch, described in Savary et al. (2015)
[doi:10.1007/s10658-015-0650-7](https://doi.org/10.1007/s10658-015-0650-7)
. Based on a fork of the 'cropsim' package, which provided only the
EPIRICE model, 'epicrop' also provides functions to retrieve and format
weather data from NASA (the National Aeronautics and Space
Administration) POWER (Prediction of Worldwide Energy Resources) and
ERA5, the fifth-generation reanalysis produced by the European Centre
for Medium-Range Weather Forecasts (ECMWF).

## See also

Useful links:

- <https://codeberg.org/adamhsparks/epicrop>

- <https://adamhsparks.codeberg.page/epicrop>

- Report bugs at <https://codeberg.org/adamhsparks/epicrop/issues>

## Author

**Maintainer**: Adam H. Sparks <adamhsparks@gmail.com>
([ORCID](https://orcid.org/0000-0002-0061-8359))

Authors:

- Adam H. Sparks <adamhsparks@gmail.com>
  ([ORCID](https://orcid.org/0000-0002-0061-8359))

- Robert Hijmans <robert.hijmans@gmail.com>
  ([ORCID](https://orcid.org/0000-0001-5872-2872)) (Original R
  implementation) \[translator, copyright holder\]

- Serge Savary <ssavary01@gmail.com>
  ([ORCID](https://orcid.org/0000-0002-6867-180X)) (Model conception and
  development in Stella) \[conceptor, copyright holder\]

- Ireno Pangga <ibpangga@yahoo.com> (Model conception, development in
  Stella and original R implementation) \[translator, copyright holder\]

- Jorrel Aunario <j.aunario@cgiar.org> (Original R implementation)
  \[translator, copyright holder\]

- Kwang-Hyung Kim <sospicy77@gmail.com> (Contributed code for modified
  Kim leaf blast and sheath blight functions and feedback on the
  implementation.) \[copyright holder\]

- Emerson Del Ponte <delponte@ufv.br>
  ([ORCID](https://orcid.org/0000-0003-4398-409X)) (Provided code for
  fetching era5 code via the 'r4pde' package and suggested fixes for
  several typos in the documentation)

Other contributors:

- Aji Sukarta <aji.ixb@gmail.com> (Helped fix bug related to SEIR model
  and establishment date) \[contributor\]
