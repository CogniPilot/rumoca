# Deep Star Maps 2020

The baked ICRF atlas is the original 4096 × 2048 linear OpenEXR by Ernie Wright at NASA’s Scientific Visualization Studio. It includes the Milky Way and catalog-derived star positions, colors, and brightness. The horizontal center is 0 hours of right ascension. Right ascension increases leftward and the north celestial pole is at the top. [NASA dataset and credits](https://science.nasa.gov/svs/deep-star-maps-2020/)

The atlas uses Hipparcos-2, Tycho-2 and Gaia DR2. Credit for Gaia data goes to ESA/Gaia/DPAC. National institutions, including participants in the Gaia Multilateral Agreement, funded the Gaia Data Processing and Analysis Consortium. [ESA's Gaia DR2 terms and credits](https://gea.esac.esa.int/archive/documentation/GDR2/Miscellaneous/sec_credit_and_citation_instructions/), [van Leeuwen (2007)](https://doi.org/10.1051/0004-6361:20078357), [Høg et al. (2000)](https://archive.eso.org/ASTROM/TYC-2/docs/aa2000a.pdf), [Gaia Collaboration et al. (2016)](https://doi.org/10.1051/0004-6361/201629272), [Gaia Collaboration et al. (2018)](https://doi.org/10.1051/0004-6361/201833051)

NASA's Scientific Visualization Studio permits reuse and redistribution of its public-domain visualizations unless the asset indicates otherwise. The published star atlas credits Ernie Wright and identifies the contributing catalogs. [NASA SVS reuse policy](https://science.nasa.gov/svs/svs-faq/), [atlas credits](https://science.nasa.gov/svs/deep-star-maps-2020/#credits)

The mean observer frame uses IAU 2000 Earth rotation and IAU 2006 precession and sidereal time. Supply UT1 and TT for the simulation date. [IERS Conventions, chapter 5](https://iers-conventions.obspm.fr/content/chapter5/icc5.pdf), [Capitaine, Wallace and Chapront (2003)](https://doi.org/10.1051/0004-6361:20031539)

SHA-256 of `starmap_2020_4k.exr` is `69b841cd048c2ef35543eb1c5819b322530e78aa4b0cab97ec1de3ef56a4ddcd`.

## Planetary and lunar ephemeris

`de440s.bsp` is the original JPL DE440 short SPICE SPK kernel. Segment times are seconds from J2000 TDB and the frame is J2000. The data contains the Sun, planetary-system barycentres, Earth, Moon, Mercury and Venus. Additional SPK kernels can supply planet centres and other satellites when a simulation needs that distinction. [Kernel download](https://naif.jpl.nasa.gov/pub/naif/generic_kernels/spk/planets/de440s.bsp) · [Park et al. (2021)](https://ssd.jpl.nasa.gov/doc/Park.2021.AJ.DE440.pdf) · [NAIF SPK format](https://naif.jpl.nasa.gov/pub/naif/toolkit_docs/FORTRAN/req/spk.html)

NAIF permits redistribution of its unmodified kernels. `de440s.bsp` is distributed byte-for-byte with the original metadata. The Modelica reader uses the published DAF/SPK format. [NAIF redistribution rules](https://naif.jpl.nasa.gov/naif/rules.html), [Acton (1996)](https://doi.org/10.1016/0032-0633%2895%2900107-7)

Update a kernel by replacing the resource and recording its SHA-256, time coverage, and target and centre IDs in the Modelica record. A replay can retain the exact kernel version it used. `Rumoca.Parsing.SPK` reads DAF metadata and type 2 position records. `Rumoca.Astronomy.spkType2State` evaluates a record in Modelica, and `Type2StateQuery` exposes the same evaluation for compiled native queries. The viewer pipeline still needs UTC-to-TDB conversions and apparent positions.
