# GNSS

`GpsSatellite` propagates a GPS LNAV broadcast record and calculates local azimuth and elevation, geometric range, and the L1 satellite-clock correction. It uses signal-flight time and rotates the ECEF position into the reception frame. `GpsSky` reports satellite health and the ephemeris fit interval. [IS-GPS-200N, Tables 20-III and 20-IV](https://www.navcen.uscg.gov/sites/default/files/pdf/gps/IS_GPS_200N.pdf)

`UrbanGpsReceiver` supplies the receiver frame to sampled `GpsL1Satellite` channels. A scenario supplies a WGS84 ellipsoid-height origin, local ENU antenna position, dated GPS week and time of week, and its reflector surfaces. Use `packSurface` to build each row from a finite triangular or rectangular `ReflectingSurface`. A world without obstacles uses zero surface rows. Start from `Examples.OpenSky` to run the full reference constellation.

The receiver distinguishes a visible direct path, a reflected-only measurement, and unavailable reception. It checks both legs of each specular bounce against the scene. Its L1 C/A model uses an ideal triangular code correlation envelope, configurable reflection amplitudes and phases, and an early-minus-late power discriminator. It reports excess length, code bias, and relative prompt power. Atmospheric errors, diffraction, diffuse scattering, multiple bounces and hardware noise are outside this model. [Gowdayyanadoddi et al., 2015](https://onlinelibrary.wiley.com/doi/10.1155/2015/983124) · [Silva et al., 2026](https://doi.org/10.1016/j.pmcj.2026.102238)

## Reference example

The example uses all 32 archived GPS broadcast records at 12:00:00 GPS time on 2025-01-01. Two records are marked unhealthy. Run the following command from the repository root with Python 3.11 or newer and the decompressed navigation file. The timestamp argument is in GPS calendar time.

```sh
python3 infra/modelica_models/tools/prepare_gps_example.py BRDC00WRD_S_20250010000_01D_MN.rnx \
  2025-01-01T12:00:00 900 modelica/Rumoca/GNSS/Examples/ReferenceNavigation.mo
```

The command writes the navigation records and the receiver's named satellite channels. The snapshot selects broadcast records whose validity covers the requested scenario duration. For a different epoch, provide a navigation file covering that time.

| Verification data | SHA-256 of the compressed file |
| --- | --- |
| [BKG/IGS broadcast RINEX](https://igs.bkg.bund.de/root_ftp/IGS/BRDC/2025/001/BRDC00WRD_S_20250010000_01D_MN.rnx.gz) | `3a84009844a5cf3cad3768d3d25f682639d82d7b65b758a0af9af3de17539f56` |
| [IGS final SP3 precise positions](https://igs.bkg.bund.de/root_ftp/IGS/products/2347/IGS0OPSFIN_20250010000_01D_15M_ORB.SP3.gz) | `25a22cfa8f39af93feedaa6d88b5f32fed3db9c2d4c310829e20f74d10d91144` |

Native simulation compared all 30 healthy records with IGS precise positions at 12:00 and 12:15 GPS time. The ECEF error was 1.76 m RMS across 60 positions and 2.62 m maximum. `Rumoca.Tests.GNSSTests` checks an independent precise-orbit row, week coordinates, record expiry, open sky, a blocked direct ray, the analytic delay from a finite wall reflection, and reflected-only reception.
