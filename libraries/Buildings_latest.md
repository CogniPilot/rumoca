# Buildings_latest

[All libraries](../README.md) · [OMC target list](https://libraries.openmodelica.org/branches/master/Buildings_latest/Buildings_latest.html)

[GitHub Actions run 53264438824](https://github.com/CogniPilot/rumoca/actions/runs/53264438824) · [`7b57471a21b408929a4b114c5064bbc07f50b091`](https://github.com/CogniPilot/rumoca/commit/7b57471a21b408929a4b114c5064bbc07f50b091)

Version **15.0.0-master** at `a81f60acc3fbf98909a3437970e68d2475cb419c`. OMC started its upstream run on 2027-01-02 01:47:28.

OpenModelica v2.0.0-dev.845+ga6d04bb2b5.rust reported 1879 models, 1859 compiled, 1855 simulated, and 1780 verified against its stored references.

On the same models as upstream, Rumoca compiled **433/1859** and completed **408/1855** simulations. Local OMC completed 1744/1855. We compared 402 traces. **379/1855 strict-high**. The 95% target is 1763.

Every upstream simulation counts toward the trace target, including missing jobs and local failures. Strict-high uses fresh OMC traces.

## Most common blockers on models simulated upstream

| Stage or outcome | Reason | Models | First example |
|---|---|---:|---|
| Instantiate | EI032 | 597 | `Buildings.Airflow.Multizone.Examples.CO2TransportStep` |
| Resolve | ER070 | 351 | `Buildings.Air.Systems.SingleZone.VAV.BaseClasses.Validation.ControllerChillerDXHeatingEconomizer` |
| ToDae | ED019 | 110 | `Buildings.Applications.DataCenters.DXCooled.Controls.Validation.CoolingMode` |
| ToDae | ED018 | 109 | `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Validation.Enable_FreProSta` |
| Instantiate | EI006 | 51 | `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.PlantRequests` |
| Resolve | ER002 | 31 | `Buildings.Examples.ScalableBenchmarks.BuildingVAV.ThermalZones.Validation.MultiZone` |
| Flatten | EF010 | 25 | `Buildings.Controls.OBC.ASHRAE.G36.Generic.Validation.TrimAndRespond` |
| ToDae | ED013 | 24 | `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.GetAbsolutePath` |
| Instantiate | EI004 | 23 | `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.CoolingCapacityWaterCooled` |
| Flatten | EF004 | 17 | `Buildings.Fluid.Geothermal.ZonedBorefields.BaseClasses.HeatTransfer.Validation.TemperatureResponseMatrix` |
| Resolve | ER007 | 15 | `Buildings.Fluid.FixedResistances.BuriedPipes.Examples.DiscretizedBuriedPipe` |
| sim_solver_fail | EL005 | 15 | `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Status_u_uAva` |
| Flatten | EF024 | 14 | `Buildings.Fluid.DXSystems.BaseClasses.Examples.DryCoil` |
| Typecheck | ET000 | 12 | `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.Validation.Analytic_20Years` |
| near |  | 12 | `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Down` |

To inspect one failure, replace `MODEL` with the full name from the table.

```sh
cargo xtask verify library-survey run --only Buildings_latest --model MODEL
```


1879 results. Of 408 trace candidates, 402 were compared, 6 skipped and 0 missing traces.

The reference compiler was OpenModelica a96aa1a-cmake.

<details><summary>Installed packages</summary>

- Buildings 15.0.0-master at `a81f60acc3fbf98909a3437970e68d2475cb419c`
- Complex 4.1.0+maint.om at `8df0769a9cee6ad04ddfff95faee64cd70f662ec`
- Modelica 4.1.0+maint.om at `8df0769a9cee6ad04ddfff95faee64cd70f662ec`
- ModelicaServices 4.1.0+maint.om at `8df0769a9cee6ad04ddfff95faee64cd70f662ec`
- ModelicaServices for Rumoca 4.1.0+default.modelica.association at `8ae3d35c24e519cb2996cab20f3b13daf2b0c50a`

</details>

The last numeric column gives the largest bounded normalized L1 error across compared channels.

| Model | Upstream | Compile | Balanced | Rumoca | Local OMC | Trace band | Channels | Max L1 | Reason |
|---|---|---|---|---|---|---|---:|---:|---|
| `Buildings.Air.Systems.SingleZone.VAV.BaseClasses.Validation.ControllerChillerDXHeatingEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.BaseClasses.Validation.ControllerEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.BaseClasses.Validation.ControllerHeatingFan` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.ChillerDXHeatingEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.Guideline36` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.OptimalStart.ConventionalSpring` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.OptimalStart.ConventionalSummer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.OptimalStart.ConventionalWinter` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.OptimalStart.Guideline36Spring` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.OptimalStart.Guideline36Summer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Air.Systems.SingleZone.VAV.Examples.OptimalStart.Guideline36Winter` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Airflow.Multizone.BaseClasses.Examples.PowerLaw` | simulated | Success | yes | sim_ok | success | high | 2 | 4.770e-17 |  |
| `Buildings.Airflow.Multizone.BaseClasses.Examples.PowerLaw05` | simulated | Success | yes | sim_ok | success | high | 3 | 4.770e-17 |  |
| `Buildings.Airflow.Multizone.BaseClasses.Examples.PowerLawFixedM` | simulated | Success | yes | sim_ok | success | high | 3 | 4.770e-17 |  |
| `Buildings.Airflow.Multizone.BaseClasses.Examples.WindPressureLowRise` | simulated | Success | yes | sim_ok | success | high | 2 | 1.789e-16 |  |
| `Buildings.Airflow.Multizone.BaseClasses.Examples.WindPressureProfile` | simulated | Success | yes | sim_ok | success | high | 2 | 3.023e-17 |  |
| `Buildings.Airflow.Multizone.Examples.CO2TransportStep` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.ChimneyShaftNoVolume` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.ChimneyShaftWithVolume` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.ClosedDoors` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.NaturalVentilation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.OneEffectiveAirLeakageArea` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.OneOpenDoor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.OneRoom` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.Orifice` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.PowerLaw` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.PressurizationData` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.ReverseBuoyancy` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.ReverseBuoyancy3Zones` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.TrickleVent` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Examples.ZonalFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.DoorOpenClosed` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.OneWayFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.OpenDoorBuoyancyDynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.OpenDoorBuoyancyPressureDynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.OpenDoorPressure` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.OpenDoorTemperature` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.ThreeRoomsContam` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Airflow.Multizone.Validation.ThreeRoomsContamDiscretizedDoor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Applications.BaseClasses.Controls.Validation.VariableSpeedPumpStage` | simulated | Success | yes | sim_ok | success | high | 45 | 1.833e-9 |  |
| `Buildings.Applications.BaseClasses.Equipment.Validation.ElectricChillerParallel` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Applications.BaseClasses.Equipment.Validation.PumpParallel` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Applications.DataCenters.ChillerCooled.Controls.Validation.ChillerStage` | simulated | Success | yes | sim_ok | success | high | 48 | 7.810e-9 |  |
| `Buildings.Applications.DataCenters.ChillerCooled.Controls.Validation.ConstantSpeedPumpStage` | simulated | Success | yes | sim_ok | success | high | 59 | 4.203e-9 |  |
| `Buildings.Applications.DataCenters.ChillerCooled.Controls.Validation.CoolingMode` | simulated | Success | yes | sim_ok | success | high | 38 | 2.438e-9 |  |
| `Buildings.Applications.DataCenters.ChillerCooled.Controls.Validation.CoolingModeNonIntegrated` | simulated | Success | yes | sim_ok | success | high | 33 | 1.572e-7 |  |
| `Buildings.Applications.DataCenters.ChillerCooled.Controls.Validation.CoolingTowerSpeed` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Controls.Validation.Reheat` | simulated | Success | yes | sim_ok | success | high | 26 | 1.050e-2 |  |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.CoolingCoilHumidifyingHeating_ClosedLoop` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.CoolingCoilHumidifyingHeating_OpenLoop` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.ElectricHeater` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.HeatExchanger` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.HeatExchanger_ResetController` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.IntegratedPrimaryLoadSide` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.IntegratedPrimaryPlantSide` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.IntegratedPrimarySecondary` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.NonIntegrated` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Equipment.Validation.WatersideEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Examples.IntegratedPrimaryLoadSideEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Examples.IntegratedPrimarySecondaryEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.ChillerCooled.Examples.NonIntegratedPrimarySecondaryEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.DXCooled.Controls.Validation.AirsideEconomizer` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.DXCooled.Controls.Validation.Compressor` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.DXCooled.Controls.Validation.CoolingMode` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Applications.DataCenters.DXCooled.Examples.DXCooledAirsideEconomizer` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.LiquidCooled.Examples.ChillerWSE` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.LiquidCooled.Examples.ChillerWSEDynamicPipes` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.LiquidCooled.Validation.ChillerWSEDesignConditionsGlycol` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Applications.DataCenters.LiquidCooled.Validation.ChillerWSEDesignConditionsWater` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.BoundaryConditions.GroundTemperature.Examples.CorrectedConvection` | simulated | Success | yes | sim_ok | success | high | 4 | 2.512e-14 |  |
| `Buildings.BoundaryConditions.GroundTemperature.Examples.CorrectedNFactors` | simulated | Success | yes | sim_ok | success | high | 4 | 1.469e-14 |  |
| `Buildings.BoundaryConditions.GroundTemperature.Examples.UndisturbedSoilTemperature` | simulated | Success | yes | sim_ok | success | high | 4 | 2.563e-14 |  |
| `Buildings.BoundaryConditions.SkyTemperature.Examples.BlackBody` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.BaseClasses.Examples.AltitudeAngle` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.BaseClasses.Examples.Declination` | simulated | Success | yes | sim_ok | success | high | 6 | 5.696e-15 |  |
| `Buildings.BoundaryConditions.SolarGeometry.BaseClasses.Examples.IncidenceAngle` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.BaseClasses.Examples.SolarAzimuth` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.BaseClasses.Examples.SolarHourAngle` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.BaseClasses.Examples.WallSolarAzimuth` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.BaseClasses.Examples.ZenithAngle` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.Examples.IncidenceAngle` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.Examples.ProjectedShadowLength` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarGeometry.Examples.ZenithAngle` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.BaseClasses.Examples.BrighteningCoefficient` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.BaseClasses.Examples.DiffuseIsotropic` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.BaseClasses.Examples.RelativeAirMass` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.BaseClasses.Examples.SkyBrightness` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.BaseClasses.Examples.SkyClearness` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.Examples.DiffuseIsotropic` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.Examples.DiffusePerez` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.Examples.DirectTiltedSurface` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.SolarIrradiation.Examples.GlobalPerezTiltedSurface` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.Validation.BESTEST.WD100` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.Validation.BESTEST.WD200` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.Validation.BESTEST.WD300` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.Validation.BESTEST.WD400` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.Validation.BESTEST.WD500` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.Validation.BESTEST.WD600` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.CheckBlackBodySkyTemperature` | simulated | Success | yes | sim_ok | success | high | 3 | 2.958e-16 |  |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.CheckPressure` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.CheckTemperature` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.ConvertTime` | simulated | Success | yes | sim_ok | success | high | 5 | 1.352e-10 |  |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.ConvertTimeNegativeStart` | simulated | Success | yes | sim_ok | success | high | 5 | 9.820e-16 |  |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.ConvertTimePositiveStart` | simulated | Success | yes | sim_ok | success | high | 5 | 2.219e-10 |  |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.EquationOfTime` | simulated | Success | yes | sim_ok | success | high | 5 | 3.534e-15 |  |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.GetAbsolutePath` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.GetAltitudeTMY3` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.GetHeaderElement` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.GetTimeSpanTMY3` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL001 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.GetTimeSpanTMY3LongHeader` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL001 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.GetTimeSpanTMY3_NonzeroStart` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL001 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.LimitMin` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.LocalCivilTime` | simulated | Success | yes | sim_ok | success | high | 5 | 8.392e-17 |  |
| `Buildings.BoundaryConditions.WeatherData.BaseClasses.Examples.SolarTime` | simulated | Success | yes | sim_ok | success | high | 12 | 3.749e-16 |  |
| `Buildings.BoundaryConditions.WeatherData.Examples.ReaderTMY3` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.Validation.DecemberToJanuary` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.Validation.OverAYear_usingOneYearData` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.Validation.ReaderTMY3HDirNor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.Validation.ReaderTMY3WindDirection` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.Validation.ThreeYears_usingTwoYearData` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.Validation.ThreeYears_usingTwoYearDataNegativeStart` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.BoundaryConditions.WeatherData.Validation.ThreeYears_usingTwoYearDataPositiveStart` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.Continuous.Examples.LimPID` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.Continuous.Examples.LimPIDWithReset` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.Continuous.Examples.NumberOfRequests` | simulated | Success | yes | sim_ok | success | high | 5 | 1.370e-9 |  |
| `Buildings.Controls.Continuous.Examples.OffTimer` | simulated | Success | yes | sim_ok | success | high | 7 | 1.604e-9 |  |
| `Buildings.Controls.Continuous.Examples.SignalRanker` | simulated | Success | yes | sim_ok | success | high | 9 | 1.905e-9 |  |
| `Buildings.Controls.Continuous.Validation.LimPIDReset` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.Continuous.Validation.OffTimerNonZeroStart` | simulated | Success | yes | sim_ok | success | high | 7 | 1.604e-9 |  |
| `Buildings.Controls.DemandResponse.Examples.ClientLBNL90` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Controls.Discrete.Examples.BooleanDelay` | simulated | Success | yes | sim_ok | success | high | 3 | 1.565e-9 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Limits.Validation.Common_LoopDisable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Limits.Validation.Common_VOut_flow` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Limits.Validation.SeparateWithAFMS` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Limits.Validation.SeparateWithDP` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Modulations.Validation.Reliefs` | simulated | Success | yes | sim_ok | success | high | 12 | 1.204e-17 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Modulations.Validation.ReturnFan` | simulated | Success | yes | sim_ok | success | high | 16 | 1.027e-17 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Validation.Enable_FreProSta` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Subsequences.Validation.Enable_TOut_hOut` | simulated | Success | yes | sim_ok | success | high | 73 | 1.412e-10 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Validation.Controller_Disable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Economizers.Validation.Controller_Mod_DamLim` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.OutdoorAirFlow.ASHRAE62_1.Validation.OutdoorAirFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.OutdoorAirFlow.Title24.Validation.OutdoorAirFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.FreezeProtection` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.FreezeProtection_Disable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.PlantRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.ReliefDamper` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.ReliefFan` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.ReliefFanGroup` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.ReturnFanAirflowTracking` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.ReturnFanDirectPressure` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.SupplyFan` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.SupplySignals` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.SetPoints.Validation.SupplyTemperature` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.MultiZone.VAV.Validation.Controller_UnspecifiedClimate` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Economizers.Subsequences.Validation.Enable_FreProSta_ZonSta` | simulated | Success | yes | sim_ok | success | high | 51 | 0.000e0 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Economizers.Subsequences.Validation.Enable_TOut_hOut` | simulated | Success | yes | sim_ok | success | high | 71 | 8.341e-11 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Economizers.Subsequences.Validation.Limits_Disable` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Economizers.Subsequences.Validation.Limits_FanSpe_VOut_flow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Economizers.Subsequences.Validation.Modulation_TSup` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Economizers.Validation.Controller_Disable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Economizers.Validation.Controller_Mod_DamLim` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.CoolingCoil` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.FreezeProtection` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.FreezeProtection_Disable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.ModeAndSetPoints` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.PlantRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.ReliefDamper` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.ReliefFan` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.ReliefFanGroup` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.ReturnFan` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.SupplyFan` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.SupplyTemperature` | simulated | Success | yes | sim_ok | success | high | 10 | 3.525e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.Supply_T` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.SetPoints.Validation.Supply_u` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.AHUs.SingleZone.VAV.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.FanCoilUnits.Subsequences.Validation.FanSpeed` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.FanCoilUnits.Subsequences.Validation.PlantRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.FanCoilUnits.Subsequences.Validation.SupplyAirTemperature` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.FanCoilUnits.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Generic.Validation.AirEconomizerHighLimits` | simulated | Success | yes | sim_ok | success | high | 26 | 5.053e-15 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Generic.Validation.TimeSuppressionNegativeStartTime` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.Generic.Validation.TimeSuppressionPositiveStartTime` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.Generic.Validation.TrimAndRespond` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Economizers.Subsequences.Validation.BypassValve` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Economizers.Subsequences.Validation.HeatExchangerPump` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Economizers.Subsequences.Validation.PredictedOutletTemperature` | simulated | Success | yes | sim_ok | success | high | 5 | 6.071e-15 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Economizers.Subsequences.Validation.Tuning_uEcoSta_uTowFanSpeMax` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Economizers.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Generic.PlantEnable.Validation.DisableChillers` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Generic.PlantEnable.Validation.Enable` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Generic.PlantEnable.Validation.EnableDevices` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Generic.Validation.ChillerLifts` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Generic.Validation.IdentifyStage` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Generic.Validation.TimerWithReset` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.HeadPressure.Subsequences.Validation.ControlLoop` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.HeadPressure.Subsequences.Validation.MappingWithWSE` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.HeadPressure.Subsequences.Validation.MappingWithoutWSE` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.HeadPressure.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.MinimumFlowBypass.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.MinimumFlowBypass.Validation.FlowSetpoint` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.ChilledWater.Subsequences.Validation.EnableLag_primary_dP` | simulated | Success | yes | sim_ok | success | high | 33 | 7.699e-9 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.ChilledWater.Subsequences.Validation.EnableLead_dedicated` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.ChilledWater.Subsequences.Validation.EnableLead_headered` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.ChilledWater.Subsequences.Validation.LocalDp_setpoint` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.ChilledWater.Subsequences.Validation.Speed_primary_localDp` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.ChilledWater.Subsequences.Validation.Speed_primary_remoteDp` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.ChilledWater.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.CondenserWater.Subsequences.Validation.EnableLead_dedicated` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.CondenserWater.Subsequences.Validation.EnableLead_headered` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.CondenserWater.Subsequences.Validation.Speed` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Pumps.CondenserWater.Validation.Controller` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.SetPoints.Validation.ChilledWaterPlantReset` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.SetPoints.Validation.ChilledWaterSupply` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.CHWIsoVal` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.DisableChiller` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.DownStartWithOn` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.DownStartWithoutOn` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.EnableCWPump` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.EnableChiller` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.HeadControl` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.NextChiller` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.ReduceDemand` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.ResetMinBypass` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.UpEndWithOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Subsequences.Validation.UpEndWithoutOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Validation.DownWithOnOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Validation.DownWithoutOnOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Validation.UpWithOnOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.Processes.Validation.UpWithoutOnOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Capacities_u` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Capacities_uLow_uHig` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.CapacityRequirement` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Change` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.ChillerIndices_u` | simulated | ToDae | no | unattempted | success | absent | — | — | ED001 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Configurator_uChiAva` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Down` | simulated | Success | yes | sim_ok | success | near | 48 | 2.000e-1 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.EfficiencyCondition` | simulated | Success | yes | sim_ok | success | deviation | 5 | 3.333e-1 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.FailsafeCondition` | simulated | Success | yes | sim_ok | success | deviation | 31 | 5.000e-1 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Initial_WSE` | simulated | Success | yes | sim_ok | success | high | 62 | 8.307e-12 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Initial_noWSE` | simulated | Success | yes | sim_ok | success | high | 36 | 1.100e-11 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.PartLoadRatios_u_uTyp` | simulated | Success | yes | sim_ok | success | high | 209 | 7.922e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Status_u_uAva` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Subsequences.Validation.Up` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Validation.SetpointController_WSE` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Staging.SetPoints.Validation.SetpointController_noWSE` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.EnabledWSE.Subsequences.Validation.IntegratedOperation` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.EnabledWSE.Subsequences.Validation.WSEOperation` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.EnabledWSE.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.ReturnWaterTemperature.Subsequences.Validation.Coupled` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.ReturnWaterTemperature.Subsequences.Validation.Enable` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.ReturnWaterTemperature.Subsequences.Validation.LessCoupled` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.ReturnWaterTemperature.Subsequences.Validation.Setpoint` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.ReturnWaterTemperature.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.FanSpeed.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.Staging.Subsequences.Validation.CellsNumber` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.Staging.Subsequences.Validation.ChangeCells` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.Staging.Subsequences.Validation.StageProcesses` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.Staging.Validation.Controller` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.Validation.WaterLevel` | simulated | Success | yes | sim_ok | success | high | 3 | 2.343e-10 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.Validation.WithWSE` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Towers.Validation.WithoutWSE` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.Plants.Chillers.Validation.Controller` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.CoolingOnly.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 11 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.CoolingOnly.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.CoolingOnly.Subsequences.Validation.Dampers` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.CoolingOnly.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.CoolingOnly.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctColdDuctMin.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 11 | 8.812e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctColdDuctMin.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctColdDuctMin.Subsequences.Validation.Dampers` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctColdDuctMin.Subsequences.Validation.Overrides` | simulated | Success | yes | sim_ok | success | high | 27 | 1.025e-15 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctColdDuctMin.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctColdDuctMin.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConDischargeSensor.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 11 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConDischargeSensor.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConDischargeSensor.Subsequences.Validation.Dampers` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConDischargeSensor.Subsequences.Validation.Overrides` | simulated | Success | yes | sim_ok | success | high | 27 | 1.025e-15 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConDischargeSensor.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConDischargeSensor.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConInletSensor.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 11 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConInletSensor.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConInletSensor.Subsequences.Validation.Dampers` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConInletSensor.Subsequences.Validation.Overrides` | simulated | Success | yes | sim_ok | success | high | 27 | 1.025e-15 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConInletSensor.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctMixConInletSensor.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctSnapActing.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 11 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctSnapActing.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctSnapActing.Subsequences.Validation.DampersDualSensors` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctSnapActing.Subsequences.Validation.DampersSingleSensors` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctSnapActing.Subsequences.Validation.Overrides` | simulated | Success | yes | sim_ok | success | high | 27 | 1.025e-15 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctSnapActing.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.DualDuctSnapActing.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanCVF.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 10 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanCVF.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanCVF.Subsequences.Validation.DamperValves` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanCVF.Subsequences.Validation.Overrides` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanCVF.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanCVF.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanVVF.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 10 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanVVF.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanVVF.Subsequences.Validation.DamperValves` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanVVF.Subsequences.Validation.Overrides` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanVVF.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.ParallelFanVVF.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.Reheat.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 13 | 2.488e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.Reheat.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.Reheat.Subsequences.Validation.DamperValves` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.Reheat.Subsequences.Validation.Overrides` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.Reheat.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.Reheat.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanCVF.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 10 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanCVF.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanCVF.Subsequences.Validation.DamperValves` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanCVF.Subsequences.Validation.Overrides` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanCVF.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanCVF.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanVVF.Subsequences.Validation.ActiveAirFlow` | simulated | Success | yes | sim_ok | success | high | 10 | 1.230e-16 |  |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanVVF.Subsequences.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanVVF.Subsequences.Validation.DamperValves` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanVVF.Subsequences.Validation.Overrides` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanVVF.Subsequences.Validation.SystemRequests` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.TerminalUnits.SeriesFanVVF.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.ThermalZones.Validation.Alarms` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.ThermalZones.Validation.ControlLoops` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.ASHRAE.G36.ThermalZones.Validation.Setpoints` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.ThermalZones.Validation.ZoneStates` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.VentilationZones.ASHRAE62_1.Validation.Setpoints` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Controls.OBC.ASHRAE.G36.VentilationZones.Title24.Validation.Setpoints` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.ZoneGroups.Validation.GroupStatus` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.ASHRAE.G36.ZoneGroups.Validation.OperationMode` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.ASHRAE.G36.ZoneGroups.Validation.ZoneGroupSystem` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.ZoneGroups.Validation.ZoneStatus` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.ASHRAE.G36.ZoneGroups.Validation.ZoneStatusDuplicator` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Controls.OBC.CDL.Conversions.Validation.BooleanToInteger` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Conversions.Validation.BooleanToReal` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Conversions.Validation.IntegerToReal` | simulated | Success | yes | sim_ok | success | high | 7 | 6.209e-13 |  |
| `Buildings.Controls.OBC.CDL.Conversions.Validation.RealToInteger` | simulated | Success | yes | sim_ok | success | high | 3 | 4.164e-15 |  |
| `Buildings.Controls.OBC.CDL.Discrete.Validation.FirstOrderHold` | simulated | Success | yes | sim_ok | success | high | 5 | 5.778e-17 |  |
| `Buildings.Controls.OBC.CDL.Discrete.Validation.Sampler` | simulated | Success | yes | sim_ok | success | high | 5 | 7.004e-17 |  |
| `Buildings.Controls.OBC.CDL.Discrete.Validation.TriggeredMax` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Discrete.Validation.TriggeredMovingMean` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Discrete.Validation.TriggeredSampler` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Discrete.Validation.UnitDelay` | simulated | Success | yes | sim_ok | success | high | 5 | 8.658e-17 |  |
| `Buildings.Controls.OBC.CDL.Discrete.Validation.ZeroOrderHold` | simulated | Success | yes | sim_ok | success | high | 5 | 5.523e-17 |  |
| `Buildings.Controls.OBC.CDL.Integers.Sources.Validation.Constant` | simulated | Success | yes | sim_ok | success | absent | — | — | comparator_failed |
| `Buildings.Controls.OBC.CDL.Integers.Sources.Validation.Pulse` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Integers.Sources.Validation.TimeTable` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.OBC.CDL.Integers.Sources.Validation.TimeTableNegativeStartTime` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Abs` | simulated | Success | yes | sim_ok | success | high | 7 | 6.209e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Add` | simulated | Success | yes | sim_ok | success | high | 13 | 6.210e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.AddParameter` | simulated | Success | yes | sim_ok | success | high | 7 | 6.209e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Change` | simulated | Success | yes | sim_ok | success | high | 17 | 3.017e-10 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Equal` | simulated | Success | yes | sim_ok | success | high | 9 | 5.718e-10 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Greater` | simulated | Success | yes | sim_ok | success | high | 13 | 4.657e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.GreaterEqual` | simulated | Success | yes | sim_ok | success | high | 9 | 4.610e-10 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.GreaterEqualThreshold` | simulated | Success | yes | sim_ok | success | high | 7 | 4.139e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.GreaterThreshold` | simulated | Success | yes | sim_ok | success | high | 7 | 4.139e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Less` | simulated | Success | yes | sim_ok | success | high | 9 | 4.610e-10 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.LessEqual` | simulated | Success | yes | sim_ok | success | high | 13 | 4.657e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.LessEqualThreshold` | simulated | Success | yes | sim_ok | success | high | 7 | 4.139e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.LessThreshold` | simulated | Success | yes | sim_ok | success | high | 7 | 4.139e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Max` | simulated | Success | yes | sim_ok | success | high | 13 | 4.657e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Min` | simulated | Success | yes | sim_ok | success | high | 13 | 4.657e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.MultiSum` | simulated | Success | yes | sim_ok | success | high | 19 | 6.210e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Multiply` | simulated | Success | yes | sim_ok | success | high | 9 | 4.610e-10 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.OnCounter` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Stage` | simulated | Success | yes | sim_ok | success | high | 10 | 4.482e-10 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Subtract` | simulated | Success | yes | sim_ok | success | high | 13 | 6.210e-13 |  |
| `Buildings.Controls.OBC.CDL.Integers.Validation.Switch` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.Constant` | simulated | Success | yes | sim_ok | success | absent | — | — | comparator_failed |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.Pulse` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.PulseNegativeStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.PulsePositiveStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.SampleTrigger` | simulated | Success | yes | sim_ok | success | high | 9 | 5.035e-2 |  |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.SampleTriggerNegativeStartTime` | simulated | Success | yes | sim_ok | success | high | 9 | 4.822e-2 |  |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.SampleTriggerPositiveStartTime` | simulated | Success | yes | sim_ok | success | high | 9 | 5.101e-2 |  |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.TimeTable` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.OBC.CDL.Logical.Sources.Validation.TimeTableNegativeStartTime` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.And` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Change` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Edge` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.FallingEdge` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Latch` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.MultiAnd` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.MultiOr` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Nand` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Nor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Not` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Or` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Proof` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Switch` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Timer` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.TimerAccumulating` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.TimerAccumulatingNegativeStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.TimerNegativeStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Toggle` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.TrueDelay` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.TrueFalseHold` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.VariablePulse` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.VariablePulseMinHold` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Logical.Validation.Xor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Psychrometrics.Validation.DewPoint_TDryBulPhi` | simulated | Success | yes | sim_ok | success | high | 6 | 1.400e-15 |  |
| `Buildings.Controls.OBC.CDL.Psychrometrics.Validation.SpecificEnthalpy_TDryBulPhi` | simulated | Success | yes | sim_ok | success | high | 3 | 5.611e-17 |  |
| `Buildings.Controls.OBC.CDL.Psychrometrics.Validation.WetBulb_TDryBulPhi` | simulated | Success | yes | sim_ok | success | high | 6 | 2.123e-15 |  |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.CalendarTimeMonths` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.CalendarTimeMonthsMinus` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.CalendarTimeMonthsPlus` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.CivilTime` | simulated | Success | yes | sim_ok | success | high | 1 | 0.000e0 |  |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.Constant` | simulated | Success | yes | sim_ok | success | absent | — | — | comparator_failed |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.Pulse` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.Ramp` | simulated | Success | yes | sim_ok | success | high | 1 | 6.114e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.Sin` | simulated | Success | yes | sim_ok | success | high | 1 | 1.870e-16 |  |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.TimeTable` | simulated | Success | yes | sim_ok | success | high | 5 | 1.625e-10 |  |
| `Buildings.Controls.OBC.CDL.Reals.Sources.Validation.TimeTableNegativeStartTime` | simulated | Success | yes | sim_ok | success | high | 5 | 7.138e-4 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Abs` | simulated | Success | yes | sim_ok | success | high | 3 | 1.179e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Acos` | simulated | Success | yes | sim_ok | success | high | 3 | 9.410e-12 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Add` | simulated | Success | yes | sim_ok | success | high | 5 | 1.959e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.AddParameter` | simulated | Success | yes | sim_ok | success | high | 3 | 1.153e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Asin` | simulated | Success | yes | sim_ok | success | high | 3 | 9.410e-12 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Atan` | simulated | Success | yes | sim_ok | success | high | 3 | 3.290e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Atan2` | simulated | Success | yes | sim_ok | success | high | 5 | 4.268e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Average` | simulated | Success | yes | sim_ok | success | high | 5 | 3.447e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Cos` | simulated | Success | yes | sim_ok | success | high | 3 | 2.162e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Derivative` | simulated | Success | yes | sim_ok | success | high | 26 | 2.354e-5 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Divide` | simulated | Success | yes | sim_ok | success | high | 5 | 4.268e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Exp` | simulated | Success | yes | sim_ok | success | high | 3 | 4.814e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Greater` | simulated | Success | yes | sim_ok | success | high | 9 | 2.566e-11 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.GreaterThreshold` | simulated | Success | yes | sim_ok | success | high | 6 | 1.845e-11 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Hysteresis` | simulated | Success | yes | sim_ok | success | high | 6 | 2.460e-10 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.IntegratorWithReset` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Less` | simulated | Success | yes | sim_ok | success | high | 9 | 9.331e-11 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.LessThreshold` | simulated | Success | yes | sim_ok | success | high | 6 | 2.454e-11 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.LimitSlewRate` | simulated | Success | yes | sim_ok | success | high | 31 | 7.491e-7 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Limiter` | simulated | Success | yes | sim_ok | success | high | 3 | 0.000e0 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Line` | simulated | Success | yes | sim_ok | success | high | 7 | 2.536e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Log` | simulated | Success | yes | sim_ok | success | high | 3 | 1.123e-16 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Log10` | simulated | Success | yes | sim_ok | success | high | 3 | 2.363e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MatrixGain` | simulated | Success | yes | sim_ok | success | high | 12 | 2.346e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MatrixMax` | simulated | Success | yes | sim_ok | success | high | 7 | 0.000e0 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MatrixMin` | simulated | Success | yes | sim_ok | success | high | 8 | 0.000e0 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Max` | simulated | Success | yes | sim_ok | success | high | 5 | 1.334e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Min` | simulated | Success | yes | sim_ok | success | high | 5 | 1.153e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Modulo` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MovingAverage` | simulated | Success | yes | sim_ok | success | high | 21 | 4.597e-4 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MovingAverage_nonZeroStart` | simulated | Success | yes | sim_ok | success | high | 21 | 3.856e-4 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MultiMax` | simulated | Success | yes | sim_ok | success | high | 1 | 0.000e0 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MultiMin` | simulated | Success | yes | sim_ok | success | high | 1 | 0.000e0 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MultiSum` | simulated | Success | yes | sim_ok | success | high | 20 | 2.344e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Multiply` | simulated | Success | yes | sim_ok | success | high | 5 | 2.704e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.MultiplyByParameter` | simulated | Success | yes | sim_ok | success | high | 3 | 2.261e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.PID` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.PIDInitialDerivativeOutput` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.PIDInitialState` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.PIDScale` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.PIDWithReset` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.PIDWithResetScale` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Ramp` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Round` | simulated | Success | yes | sim_ok | success | high | 11 | 6.208e-13 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Sin` | simulated | Success | yes | sim_ok | success | high | 3 | 1.926e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Sort` | simulated | Success | yes | sim_ok | success | high | 35 | 3.750e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Sqrt` | simulated | Success | yes | sim_ok | success | high | 3 | 1.105e-16 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Subtract` | simulated | Success | yes | sim_ok | success | high | 5 | 1.153e-17 |  |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Switch` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Reals.Validation.Tan` | simulated | Success | yes | sim_ok | success | high | 3 | 3.330e-17 |  |
| `Buildings.Controls.OBC.CDL.Routing.Validation.BooleanExtractSignal` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.BooleanExtractor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.BooleanScalarReplicator` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.BooleanVectorFilter` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.BooleanVectorReplicator` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.IntegerExtractSignal` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.IntegerExtractor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.IntegerScalarReplicator` | simulated | Success | yes | sim_ok | success | high | 7 | 4.168e-15 |  |
| `Buildings.Controls.OBC.CDL.Routing.Validation.IntegerVectorFilter` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.IntegerVectorReplicator` | simulated | Success | yes | sim_ok | success | high | 14 | 4.168e-15 |  |
| `Buildings.Controls.OBC.CDL.Routing.Validation.RealExtractSignal` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.RealExtractor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.RealScalarReplicator` | simulated | Success | yes | sim_ok | success | high | 5 | 2.235e-17 |  |
| `Buildings.Controls.OBC.CDL.Routing.Validation.RealVectorFilter` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.CDL.Routing.Validation.RealVectorReplicator` | simulated | Success | yes | sim_ok | success | high | 10 | 2.235e-17 |  |
| `Buildings.Controls.OBC.CDL.Utilities.Validation.Assert` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.CDL.Utilities.Validation.SunRiseSet` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.CDL.Utilities.Validation.SunRiseSetNegativeStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.CDL.Utilities.Validation.SunRiseSetPositiveStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.OutdoorLights.Validation.DaylightControlled` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.OBC.RadiantSystems.Cooling.Validation.HighMassSupplyTemperature_TRoomRelHum` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.RadiantSystems.Cooling.Validation.HighMassSupplyTemperature_TSurRelHum` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.RadiantSystems.Heating.Validation.HighMassSupplyTemperature_TRoom` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Shade.Validation.Shade_H` | simulated | Success | yes | sim_ok | success | high | 3 | 1.269e-10 |  |
| `Buildings.Controls.OBC.Shade.Validation.Shade_T` | simulated | Success | yes | sim_ok | success | high | 3 | 4.109e-9 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_Btu` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_BtuPerHour` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_bar` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_cfm` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_degC` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_degF` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_gal` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_hp` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_inH2O` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_psi` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_quad` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.From_ton` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_Btu` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_BtuPerHour` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_bar` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_cfm` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_degC` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_degF` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_gal` | simulated | Success | yes | sim_ok | success | high | 4 | 4.930e-32 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_hp` | simulated | Success | yes | sim_ok | success | high | 4 | 1.776e-15 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_inH2O` | simulated | Success | yes | sim_ok | success | high | 4 | 5.684e-14 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_psi` | simulated | Success | yes | sim_ok | success | high | 4 | 4.337e-19 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_quad` | simulated | Success | yes | sim_ok | success | high | 4 | 2.220e-16 |  |
| `Buildings.Controls.OBC.UnitConversions.Validation.To_ton` | simulated | Success | yes | sim_ok | success | high | 4 | 3.155e-30 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.AutoTuner.AMIGO.BaseClasses.Validation.PIDDerivativeTime` | simulated | Success | yes | sim_ok | success | high | 5 | 2.310e-16 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.AutoTuner.AMIGO.BaseClasses.Validation.PIDGain` | simulated | Success | yes | sim_ok | success | high | 7 | 4.318e-17 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.AutoTuner.AMIGO.BaseClasses.Validation.PIDIntegralTime` | simulated | Success | yes | sim_ok | success | high | 5 | 4.318e-17 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.AutoTuner.AMIGO.BaseClasses.Validation.PIGain` | simulated | Success | yes | sim_ok | success | high | 7 | 1.710e-16 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.AutoTuner.AMIGO.BaseClasses.Validation.PIIntegralTime` | simulated | Success | yes | sim_ok | success | high | 5 | 4.318e-17 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.AutoTuner.AMIGO.Validation.PI` | simulated | Success | yes | sim_ok | success | high | 8 | 1.710e-16 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.AutoTuner.AMIGO.Validation.PID` | simulated | Success | yes | sim_ok | success | high | 9 | 2.358e-16 |  |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Relay.BaseClasses.Validation.HalfPeriodRatio` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Relay.BaseClasses.Validation.NormalizedTimeDelay` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Relay.BaseClasses.Validation.OnOffPeriod` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Relay.BaseClasses.Validation.SamplerWithResetThreshold` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Relay.BaseClasses.Validation.TuningMonitor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Relay.Validation.Controller` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Relay.Validation.ResponseProcess` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.SystemIdentification.FirstOrderTimeDelay.BaseClasses.Validation.Gain` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.SystemIdentification.FirstOrderTimeDelay.BaseClasses.Validation.TimeConstantDelay` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.SystemIdentification.FirstOrderTimeDelay.Validation.ControlProcessModel` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Validation.DirectActingPIDWithFirstOrderAMIGO` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Validation.DirectActingPIWithFirstOrderAMIGO` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Validation.ReverseActingPIDWithFirstOrderAMIGO` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.PIDWithAutotuning.Validation.ReverseActingPIWithFirstOrderAMIGO` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.SetPoints.Validation.SupplyReturnTemperatureReset` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Controls.OBC.Utilities.SetPoints.Validation.SupplyReturnTemperatureResetExponent` | simulated | Success | yes | sim_ok | success | high | 7 | 1.895e-15 |  |
| `Buildings.Controls.OBC.Utilities.Validation.OptimalStartCoolingNegativeStartTime` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.Validation.OptimalStartCoolingPositiveStartTime` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.Validation.OptimalStartHeating` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.Validation.OptimalStartHeatingCooling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.Validation.OptimalStartNoHeatingNoCooling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.Validation.PIDWithEnable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.OBC.Utilities.Validation.PIDWithInputGains` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.Predictors.BaseClasses.Examples.SampleStart` | simulated | Success | yes | sim_ok | success | absent | — | — | comparator_failed |
| `Buildings.Controls.Predictors.Examples.BESTEST` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Controls.Predictors.Validation.ConstantInput` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.Predictors.Validation.ConstantInputDayOfAdjustment` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.Predictors.Validation.LinearInput` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Controls.Predictors.Validation.LinearInputDayOfAdjustment` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Controls.Predictors.Validation.SineInput` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.Predictors.Validation.SineInputDayOfAdjustment` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Controls.SetPoints.Examples.OccupancySchedule` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.SetPoints.Examples.SupplyReturnTemperatureReset` | simulated | Success | yes | sim_ok | success | high | 8 | 1.509e-10 |  |
| `Buildings.Controls.SetPoints.Examples.Table` | simulated | Success | yes | sim_ok | success | high | 5 | 3.737e-17 |  |
| `Buildings.Controls.SetPoints.Validation.OccupancyScheduleNegativeStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.SetPoints.Validation.OccupancySchedulePositiveStartTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Controls.Sources.Examples.DayType` | simulated | Success | yes | sim_ok | success | high | 21 | 0.000e0 |  |
| `Buildings.DHC.ETS.BaseClasses.Validation.CollectorDistributor` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Combined.Examples.HeatRecoveryHeatPump` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Combined.Subsystems.Validation.HeatExchanger` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.ETS.Combined.Subsystems.Validation.HeatPump` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Combined.Subsystems.Validation.HeatPumpDHWTank` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Combined.Subsystems.Validation.SwitchBox` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.ETS.Combined.Subsystems.Validation.WatersideEconomizer` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.ETS.Combined.Validation.HeatRecoveryHeatPump` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Combined.Validation.HeatRecoveryHeatPumpWSE` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Cooling.Examples.Direct` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Cooling.Examples.Indirect` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Heating.Examples.Direct` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.ETS.Heating.Examples.Indirect` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Examples.Combined.ETSHeatRecoveryHeatPump_BuildingTimeSeries.WithDHW` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Examples.Combined.ETSHeatRecoveryHeatPump_BuildingTimeSeries.WithoutDHW` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Examples.Combined.SeriesConstantFlow` | simulated | Resolve | — | unattempted | timeout | absent | — | — | ER070 |
| `Buildings.DHC.Examples.Combined.SeriesVariableFlow` | simulated | Resolve | — | unattempted | timeout | absent | — | — | ER070 |
| `Buildings.DHC.Examples.Combined.SeriesVariableFlowAgentControl` | simulated | Resolve | — | unattempted | timeout | absent | — | — | ER070 |
| `Buildings.DHC.Examples.Cooling.ElectricChillersDirectETS` | simulated | Resolve | — | unattempted | timeout | absent | — | — | ER070 |
| `Buildings.DHC.Examples.Steam.SingleBoiler` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Controls.Validation.MixingValveControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Examples.CouplingRCZ1Valve` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Examples.CouplingRCZ6` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Examples.CouplingSpawnZ1` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Examples.CouplingSpawnZ6` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Examples.CouplingTimeSeries` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Examples.CouplingTimeSeriesSingleLoop` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Validation.BenchmarkFlowDistribution1` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Validation.BenchmarkFlowDistribution2` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Validation.BuildingWithETS` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.DHC.Loads.BaseClasses.Validation.FlowDistributionPumpControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Validation.GetPeakLoad` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.DHC.Loads.BaseClasses.Validation.SimpleRoomODE` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.BaseClasses.Validation.TerminalUnitScaling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.Combined.Examples.BuildingTimeSeriesWithETS` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.DHC.Loads.Combined.Examples.BuildingTimeSeriesWithETSDHWTank` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.DHC.Loads.Cooling.Examples.BuildingTimeSeriesWithETS` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.Heating.Examples.BuildingTimeSeriesWithETS` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.HotWater.Examples.HeaterAndFixtureDirectHeatExchangerWithElectricHeat` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.HotWater.Examples.StorageTankWithExternalHeatExchanger` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Loads.Steam.BaseClasses.Examples.ControlVolumeCondensation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Loads.Steam.BaseClasses.Examples.SteamTrap` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Loads.Steam.BaseClasses.Examples.ValveSelfActing` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Loads.Steam.Examples.BuildingTimeSeriesAtETS` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Networks.Connections.Examples.Connection1PipeExample` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Networks.Connections.Examples.Connection2PipeExample` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Networks.Controls.Examples.AgentPump1PipeExample` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Networks.Controls.Examples.MainPump1PipeExample` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Networks.Examples.Distribution1PipeExample` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Networks.Examples.Distribution2PipeExample` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Networks.Pipes.Validation.Pipe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Networks.Steam.Examples.ConnectionCondensatePipe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Networks.Steam.Examples.DistributionCondensatePipe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Controls.BaseClasses.Validation.StageIndex` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.DHC.Plants.Combined.Controls.BaseClasses.Validation.StagingPlant` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.DHC.Plants.Combined.Controls.BaseClasses.Validation.StagingPump` | simulated | ToDae | — | unattempted | success | absent | — | — | ED010 |
| `Buildings.DHC.Plants.Combined.Examples.AllElectricCWStorage` | simulation failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.ChillerGroup` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.ChillerHeatRecoveryGroup` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.CoolingTowerGroup` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.HeatPumpGroup` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.MultiplePumpsDp` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.MultiplePumpsFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.MultiplePumpsSpeed` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Subsystems.Validation.ValveOpeningFlowBalancing` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Combined.Validation.AllElectricCWStorage` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Cooling.BaseClasses.Validation.IdealUser` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Cooling.Controls.Validation.ChilledWaterBypass` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Cooling.Controls.Validation.ChilledWaterPumpSpeed` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Cooling.Controls.Validation.ChillerStage` | simulated | Success | yes | sim_ok | success | high | 52 | 6.996e-8 |  |
| `Buildings.DHC.Plants.Cooling.Controls.Validation.TankStatus` | simulated | Success | yes | sim_ok | success | high | 14 | 1.123e-8 |  |
| `Buildings.DHC.Plants.Cooling.Examples.ElectricChillerParallel` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Cooling.Examples.StoragePlantDualSource` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Cooling.Subsystems.Examples.CoolingTowersParallel` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Cooling.Subsystems.Examples.CoolingTowersWithBypass` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.DHC.Plants.Steam.BaseClasses.Examples.BoilerPolynomial` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Steam.BaseClasses.Examples.ControlVolumeEvaporation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.DHC.Plants.Steam.Examples.SingleBoiler` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Electrical.AC.OnePhase.Conversion.Examples.ACACConverter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Conversion.Examples.ACACTransformer` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Conversion.Examples.ACACTransformerFull` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Conversion.Examples.ACDCConverter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Examples.GeneratorLoadGrid` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Examples.GridDCLoad` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Lines.Examples.ACLine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Lines.Examples.ACLine_L` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Lines.Examples.ACLine_R` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Lines.Examples.ACLine_RL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Lines.Examples.ACSimpleGrid` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Loads.Examples.DynamicLoads` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Loads.Examples.ParallelLoads` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Loads.Examples.ParallelResistors` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Loads.Examples.TestImpedance` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Loads.Examples.ThreePhases` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Loads.Examples.VariableImpedance` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Sensors.Examples.GeneralizedSensor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Sensors.Examples.Probe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Sources.Examples.FixedVoltageSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Sources.Examples.PVPanels` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Sources.Examples.VariablePowerSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Sources.Examples.WindTurbine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.OnePhase.Storage.Examples.AcBattery` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Conversion.Examples.ACACConverter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Conversion.Examples.ACACTransformer` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Conversion.Examples.ACACTransformerFull` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Conversion.Examples.ACDCConverter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Lines.Examples.ACLine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Lines.Examples.ACLineMedium` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Lines.Examples.ACLine_L` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Lines.Examples.ACLine_R` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Lines.Examples.ACLine_RL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Lines.Examples.ACSimpleGrid` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Lines.Examples.ACSimpleGridMedium` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI027 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Loads.Examples.Impedances` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Loads.Examples.ParallelLoads` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Loads.Examples.ThreePhases` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Sensors.Examples.GeneralizedSensor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Sensors.Examples.Probe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Sources.Examples.FixedVoltageSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Sources.Examples.PVPanels` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Sources.Examples.VariablePowerSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Sources.Examples.WindTurbine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesBalanced.Storage.Examples.AcBattery` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.Converter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.Transformer` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.TransformerDD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.TransformerFull` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.TransformerStepDownDY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.TransformerStepDownYD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.TransformerStepUpDY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Conversion.Examples.TransformerStepUpYD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Interfaces.Examples.WyeToDelta` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLineMatrix_RL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLineMatrix_RLC` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLineMatrix_RLC_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLineMatrix_RL_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_L` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_L_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_R` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_RL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_RLC` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_RLC_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_RL_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACLine_R_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACSimpleGrid` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI027 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Lines.Examples.ACSimpleGrid_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI027 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Loads.Examples.Impedances` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Loads.Examples.LoadCtrl` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Loads.Examples.Loads` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Loads.Examples.Loads_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sensors.Examples.Sensors` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sources.Examples.FixedVoltageSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sources.Examples.PVPanels` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sources.Examples.PVPanels_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sources.Examples.WindTurbine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sources.Examples.WindTurbine_N` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sources.Validation.GroundingTransformer` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Sources.Validation.GroundingTransformerFault` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepDown.DD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepDown.DY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepDown.YD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepDown.YY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepUp.DD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepUp.DY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepUp.YD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.BalancedStepUp.YY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepDown.DD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepDown.DY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepDown.YD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepDown.YY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepUp.DD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepUp.DY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepUp.YD` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.AC.ThreePhasesUnbalanced.Validation.IEEETests.Test4NodesFeeder.UnbalancedStepUp.YY` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Conversion.Examples.DCDCConverter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Lines.Examples.DCLine` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Lines.Examples.DCLines` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Lines.Examples.DCLinesLinearized` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Lines.Examples.RCModel` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Lines.Examples.Resistance` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Loads.Examples.LinearizedLoad` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Loads.Examples.Resistor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Loads.Examples.VariableLoad` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Sensors.Examples.GeneralizedSensor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Sources.Examples.PVSimple` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Sources.Examples.PVSimpleOriented` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Sources.Examples.VoltageSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Sources.Examples.WindTurbine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.DC.Storage.Examples.Battery` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.Examples.RenewableSources` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Electrical.Transmission.Functions.Validation.SelectCable_low` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Electrical.Transmission.Functions.Validation.SelectCable_med` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Electrical.Utilities.Examples.TestVoltageCTRL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.BatteryControl` | simulated | Success | yes | sim_ok | success | high | 50 | 6.954e-4 |  |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.ChillerSetPointControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.ChillerSwitch` | simulated | Success | yes | sim_ok | success | high | 10 | 1.557e-11 |  |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.KMinusU` | simulated | Success | yes | sim_ok | success | high | 3 | 2.367e-16 |  |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.LinearPiecewiseTwo` | simulated | Success | yes | sim_ok | success | high | 8 | 1.054e-14 |  |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.RequestCounter` | simulated | Success | yes | sim_ok | success | high | 6 | 9.117e-9 |  |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.TrimAndRespond` | simulated | Success | yes | sim_ok | success | high | 48 | 3.743e-2 |  |
| `Buildings.Examples.ChillerPlant.DataCenter.BaseClasses.Controls.Examples.WSEControl` | simulated | Success | yes | sim_ok | success | high | 25 | 1.935e-9 |  |
| `Buildings.Examples.ChillerPlant.DataCenter.ContinuousTimeControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.ChillerPlant.DataCenter.DiscreteTimeControl` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.ChillerPlant.DataCenter.Renewables` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.ChillerPlant.Guideline36.ClosedLoop` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Examples.DualFanDualDuct.ClosedLoop` | simulated | Resolve | — | unattempted | timeout | absent | — | — | ER070 |
| `Buildings.Examples.DualFanDualDuct.Controls.Examples.PreHeatCoil` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.DualFanDualDuct.Controls.Examples.RoomMixingBox` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.FanCoils.FourPipe` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.HydronicHeating.TwoRoomsWithStorage` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.ScalableBenchmarks.BuildingVAV.Examples.OneFloor_OneZone` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.ScalableBenchmarks.BuildingVAV.Examples.TwoFloor_TwoZone` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.ScalableBenchmarks.BuildingVAV.ThermalZones.Validation.MultiZone` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.Examples.ScalableBenchmarks.BuildingVAV.ThermalZones.Validation.ThermalZone` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.Examples.SimpleHouse` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.Boiler.System1` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.Boiler.System2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.Boiler.System3` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.Boiler.System4` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.Boiler.System5` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.Boiler.System6` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.Boiler.System7` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.CDL.Controls.Validation.BoilerReturn` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.CDL.Controls.Validation.EquipmentOnOff` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Examples.Tutorial.CDL.Controls.Validation.RadiatorSupply` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.CDL.Controls.Validation.SystemOnOff` | simulated | Success | yes | sim_ok | success | high | 16 | 1.213e-11 |  |
| `Buildings.Examples.Tutorial.CDL.System1` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.CDL.System2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.CDL.System3` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.CDL.System4` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.CDL.System5` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.CDL.System6` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.Tutorial.SimpleHouse.SimpleHouse0` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Examples.Tutorial.SimpleHouse.SimpleHouse1` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Examples.Tutorial.SimpleHouse.SimpleHouse2` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Examples.Tutorial.SimpleHouse.SimpleHouse3` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.SimpleHouse.SimpleHouse4` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.SimpleHouse.SimpleHouse5` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.SimpleHouse.SimpleHouse6` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.SpaceCooling.System1` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.SpaceCooling.System2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.Tutorial.SpaceCooling.System3` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Examples.VAVCO2.VAVSystemCTControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.VAVReheat.ASHRAE2006` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.VAVReheat.BaseClasses.Controls.Examples.OperationModes` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.VAVReheat.BaseClasses.Controls.Examples.RoomVAV` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.VAVReheat.BaseClasses.Controls.Examples.SupplyAirTemperature` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.VAVReheat.BaseClasses.Controls.Examples.SystemHysteresis` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Examples.VAVReheat.Guideline36` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Examples.VAVReheat.Validation.Guideline36SteadyState` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Examples.VAVReheat.Validation.TraceSubstance` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Actuators.BaseClasses.Examples.EqualPercentageDerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 2 | 2.315e-6 |  |
| `Buildings.Fluid.Actuators.Dampers.Examples.Damper` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Dampers.Examples.MixingBox` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Dampers.Examples.MixingBoxMinimumFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Dampers.Examples.VAVBoxExponential` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Dampers.Validation.PressureIndependent` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Actuators.Motors.Examples.IdealMotor` | simulated | Success | yes | sim_ok | success | high | 13 | 3.926e-9 |  |
| `Buildings.Fluid.Actuators.Valves.Examples.ThreeWayValves` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Valves.Examples.TwoWayValvePressureIndependent` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Valves.Examples.TwoWayValveTable` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Valves.Examples.TwoWayValves` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Valves.Examples.TwoWayValvesMotor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Valves.Examples.TwoWayValvesTable` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Valves.Validation.ThreeWayValveParameterization` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Actuators.Valves.Validation.TwoWayValveParameterization` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.AirFilters.BaseClasses.Validation.FiltrationEfficiency` | simulated | ToDae | — | unattempted | success | absent | — | — | ED020 |
| `Buildings.Fluid.AirFilters.BaseClasses.Validation.FlowCoefficientCorrection` | simulated | Success | yes | sim_ok | success | high | 3 | 2.873e-16 |  |
| `Buildings.Fluid.AirFilters.BaseClasses.Validation.MassAccumulation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Fluid.AirFilters.BaseClasses.Validation.MassTransfer` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.AirFilters.BaseClasses.Validation.PressureDropWithVaryingFlowCoefficient` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.AirFilters.Examples.SpaceCooling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.AirFilters.Validation.Empirical` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_dp_DerivativeCheck` | simulated | Success | yes | sim_ok | success | near | 4 | 1.855e-1 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_dp_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | deviation | 7 | 2.136e-1 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_dp_inv_DerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 4 | 1.417e-2 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_dp_inv_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | deviation | 7 | 8.823e-1 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_m_flow_DerivativeCheck` | simulated | Success | yes | sim_ok | success | near | 4 | 5.718e-2 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_m_flow_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | high | 13 | 4.335e-8 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_m_flow_inv_DerivativeCheck` | simulated | Success | yes | sim_ok | success | near | 4 | 1.846e-1 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.BasicFlowFunction_m_flow_inv_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | deviation | 7 | 3.094e-1 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.ExactInverses` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InverseFlowFunctions` | simulated | Success | yes | sim_ok | success | high | 5 | 9.849e-16 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InversePowerLaws` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingBasicFlowFunction_dp` | simulated | Success | yes | sim_ok | success | high | 2 | 1.958e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingBasicFlowFunction_dp_inv` | simulated | Success | yes | sim_ok | success | high | 2 | 5.185e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingBasicFlowFunction_m_flow` | simulated | Success | yes | sim_ok | success | high | 2 | 4.911e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingBasicFlowFunction_m_flow_inv` | simulated | Success | yes | sim_ok | success | high | 2 | 1.981e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingPowerLaw_dp` | simulated | Success | yes | sim_ok | success | high | 2 | 1.674e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingPowerLaw_dp_inv` | simulated | Success | yes | sim_ok | success | high | 2 | 3.107e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingPowerLaw_m_flow` | simulated | Success | yes | sim_ok | success | high | 2 | 3.140e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.InvertingPowerLaw_m_flow_inv` | simulated | Success | yes | sim_ok | success | high | 2 | 1.648e-12 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_dp` | simulated | Success | yes | sim_ok | success | high | 4 | 6.175e-17 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_dp_DerivativeCheck` | simulated | Success | yes | sim_ok | success | near | 4 | 6.041e-2 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_dp_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | near | 7 | 9.589e-2 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_dp_inv_DerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 4 | 4.785e-2 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_dp_inv_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | near | 7 | 1.998e-1 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_m_flow_DerivativeCheck` | simulated | Success | yes | sim_ok | success | near | 4 | 6.939e-2 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_m_flow_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | deviation | 7 | 2.032e-1 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_m_flow_inv_DerivativeCheck` | simulated | Success | yes | sim_ok | success | near | 4 | 7.972e-2 |  |
| `Buildings.Fluid.BaseClasses.FlowModels.Validation.PowerLaw_m_flow_inv_DerivativeCheck2` | simulated | Success | yes | sim_ok | success | high | 7 | 3.828e-2 |  |
| `Buildings.Fluid.BaseClasses.Validation.ActuatorFilter` | simulated | Success | yes | sim_ok | success | high | 19 | 1.009e-6 |  |
| `Buildings.Fluid.BaseClasses.Validation.MassFlowRateMultiplier` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Boilers.Examples.BoilerPolynomial` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Boilers.Examples.BoilerPolynomialClosedLoop` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Boilers.Examples.BoilerTable` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Boilers.Validation.BoilerTableEfficiencyCurves` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.AssertFuelFlow` | simulated | Success | yes | sim_ok | success | high | 4 | 8.908e-10 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.AssertPower` | simulated | Success | yes | sim_ok | success | high | 4 | 7.542e-9 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.AssertWaterFlow` | simulated | Success | yes | sim_ok | success | high | 8 | 1.403e-10 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.AssertWaterTemperature` | simulated | Success | yes | sim_ok | success | high | 4 | 6.678e-11 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.Controller` | simulated | Success | yes | sim_ok | success | high | 23 | 1.664e-3 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.CoolDown` | simulated | Success | yes | sim_ok | success | high | 10 | 2.639e-10 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.EnergyConversion` | simulated | Success | yes | sim_ok | success | high | 45 | 1.589e-1 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.EnergyConversionNormal` | simulated | Success | yes | sim_ok | success | high | 9 | 1.518e-12 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.EnergyConversionWarmUp` | simulated | Success | yes | sim_ok | success | high | 12 | 1.667e-13 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.EngineTemperature` | simulated | Success | yes | sim_ok | success | high | 10 | 1.135e-5 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.FilterPower` | simulated | Success | yes | sim_ok | success | high | 6 | 5.275e-9 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.PowerConsumption` | simulated | Success | yes | sim_ok | success | high | 25 | 3.742e-10 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.StandBy` | simulated | Success | yes | sim_ok | success | high | 12 | 3.684e-10 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.WarmUpTemperature` | simulated | Success | yes | sim_ok | success | high | 18 | 6.683e-11 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.WarmUpTimeDelay` | simulated | Success | yes | sim_ok | success | high | 17 | 2.839e-10 |  |
| `Buildings.Fluid.CHPs.BaseClasses.Validation.WaterFlowControl` | simulated | Success | yes | sim_ok | success | high | 5 | 3.052e-2 |  |
| `Buildings.Fluid.CHPs.OrganicRankine.BaseClasses.Validation.DryFluid` | simulated | Success | yes | sim_ok | success | high | 24 | 5.821e-11 |  |
| `Buildings.Fluid.CHPs.OrganicRankine.BaseClasses.Validation.WetFluid` | simulated | Success | yes | sim_ok | success | high | 24 | 5.821e-11 |  |
| `Buildings.Fluid.CHPs.OrganicRankine.Examples.ORCHotWater` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.CHPs.OrganicRankine.Validation.VariableSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.CHPs.Validation.ElectricalFollowing` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.CHPs.Validation.ThermalFollowing` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Chillers.Examples.AbsorptionIndirectSteam` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Examples.AbsorptionIndirectSteamVaryingLoad` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Examples.Carnot_TEva` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Examples.Carnot_y` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Examples.ElectricEIR` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Examples.ElectricEIR_AirCooled` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Examples.ElectricEIR_HeatRecovery` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Examples.ElectricReformulatedEIR` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Examples.CarnotWithLosses` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Examples.LargeScaleWaterToWater` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Examples.Modular` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Validation.Carnot_y` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Validation.ConstantCarnotEffectiveness` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Validation.TableData2D` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Validation.TableData2DLoadDep` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Validation.TableData2DLoadDep_AirCooled` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.ModularReversible.Validation.TableData2DLoadDep_HeatRecovery` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.AbsorptionIndirectSteam_EnergyPlus` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.CarnotVerifyCOP` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.CarnotVerifyEtaCarnot` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.Carnot_TEva_2ndLaw` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.Carnot_TEva_HighTemperature` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.Carnot_TEva_LimitedCapacity` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.Carnot_TEva_etaPL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.Carnot_TEva_reverseFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Chillers.Validation.Carnot_y_etaPL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.BaseClasses.Examples.CapacityAirSource` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Fluid.DXSystems.BaseClasses.Examples.DryCoil` | simulated | Flatten | — | unattempted | error | absent | — | — | EF024 |
| `Buildings.Fluid.DXSystems.Cooling.AirSource.Examples.MultiStage` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.AirSource.Examples.SingleSpeed` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.AirSource.Examples.SpaceCooling` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Fluid.DXSystems.Cooling.AirSource.Examples.VariableSpeed` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.AirSource.Validation.SingleSpeed` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.AirSource.Validation.SingleSpeedPLR` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.ApparatusDewPoint` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.ApparatusDryPoint` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.Condensation` | simulated | Success | yes | sim_ok | success | high | 5 | 3.226e-15 |  |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.CoolingCapacityWaterCooled` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.DXCooling` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.DryWetSelector` | simulated | Success | yes | sim_ok | success | high | 10 | 4.644e-17 |  |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.EvaporationFlowReversal` | simulated | Success | yes | sim_solver_fail | error | absent | — | — | EL001 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.EvaporationPulse` | simulated | Success | yes | sim_solver_fail | error | absent | — | — | EL001 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.InputPower` | simulated | Success | yes | sim_ok | success | high | 9 | 2.393e-16 |  |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.SensibleHeatRatio` | simulated | Success | yes | sim_ok | success | high | 7 | 3.333e-11 |  |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.SpeedSelect` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.SpeedShift` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.UACp` | simulated | Success | yes | sim_ok | success | absent | — | — | comparator_failed |
| `Buildings.Fluid.DXSystems.Cooling.BaseClasses.Examples.WetCoil` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Fluid.DXSystems.Cooling.WaterSource.Examples.MultiStage` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.WaterSource.Examples.SingleSpeed` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.WaterSource.Examples.VariableSpeed` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.WaterSource.Validation.VariableSpeedEnergyPlus` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Cooling.WaterSource.Validation.VariableSpeedEnergyPlusPartLoad` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Heating.AirSource.Examples.SingleSpeed` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Heating.AirSource.Validation.SingleSpeed_OnDemandResistiveDefrost` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Heating.AirSource.Validation.SingleSpeed_OnDemandReverseCycleDefrost` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Heating.AirSource.Validation.SingleSpeed_TimedResistiveDefrost` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DXSystems.Heating.AirSource.Validation.SingleSpeed_TimedReverseCycleDefrost` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.DataCenters.CDUs.LiquidToLiquid.Examples.CDU_epsNTU` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.CDUs.LiquidToLiquid.Examples.CDU_epsNTU_externalControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.Air.Examples.Rack_P` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.BaseClasses.Validation.ControlledFan` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.Hybrid.Examples.AirLiquid` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.Hybrid.Examples.AirLiquidRearDoorHexActive` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.Hybrid.Examples.AirLiquidRearDoorHexPassive` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.Hybrid.Examples.AirRearDoorHexActive` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.Hybrid.Examples.AirRearDoorHexPassive` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.Liquid.BaseClasses.Examples.CaseTemperature` | simulated | Success | yes | sim_ok | success | high | 5 | 1.214e-14 |  |
| `Buildings.Fluid.DataCenters.Racks.Liquid.Examples.ColdPlateR_P` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.DataCenters.Racks.RearDoorHeatExchangers.Examples.Active` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.DataCenters.Racks.RearDoorHeatExchangers.Examples.Passive` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Delays.Examples.Delay` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.FlowSystem.Basic` | simulation failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.FlowSystem.Simplified1` | simulation failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.FlowSystem.Simplified2` | simulated | Instantiate | — | unattempted | timeout | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.FlowSystem.Simplified3` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.FlowSystem.Simplified4` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.FlowSystem.Simplified5` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.FlowSystem.Simplified6` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.Example1v1` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.Example1v2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.Example2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.Example3` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.Example4` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.Example5` | simulated | Success | yes | sim_ok | success | high | 1 | 1.769e-6 |  |
| `Buildings.Fluid.Examples.Performance.Example6` | simulated | Success | yes | sim_ok | success | high | 1001 | 3.245e-2 |  |
| `Buildings.Fluid.Examples.Performance.Example7` | simulated | Success | yes | sim_ok | success | high | 500 | 3.246e-2 |  |
| `Buildings.Fluid.Examples.Performance.Example8` | simulated | Success | yes | sim_ok | success | high | 2 | 3.877e-17 |  |
| `Buildings.Fluid.Examples.Performance.PressureDrop.ParallelDp` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.ParallelDpOptimised` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.ParallelFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.ParallelFlowOptimised` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesDp` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesDpOptimised` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesFlowOptimised` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesParallelDp` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesParallelDpOptimised` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesParallelFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.Performance.PressureDrop.SeriesParallelFlowOptimised` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Examples.ResistanceVolumeFlowReversal` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Adaptors.Examples.ThermalZoneHVACNoExhaust` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.FMI.Adaptors.Examples.ThermalZoneHVACWithExhaust` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.FMI.Conversion.Validation.AirToOutlet` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Conversion.Validation.AirToOutletFlowReversal` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Conversion.Validation.InletToAirDryAir` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Conversion.Validation.InletToAirDryAirCO2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Conversion.Validation.InletToAirMoistAir` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Conversion.Validation.InletToAirMoistAirCO2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.ExportContainers.Validation.RoomHVAC` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Validation.FlowSplitter_u` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Fluid.FMI.Validation.HeaterFan` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Validation.HeaterFanPressureDriven` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FMI.Validation.HeaterFan_noReverseFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.BuriedPipes.Examples.DiscretizedBuriedPipe` | simulated | Resolve | — | unattempted | timeout | absent | — | — | ER007 |
| `Buildings.Fluid.FixedResistances.BuriedPipes.Examples.PipeGroundCoupling` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.BuriedPipes.Examples.SingleBuriedPipe` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.BuriedPipes.Examples.TwoBuriedPipes` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.BuriedPipes.Examples.TwoPipesConduit` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.BuriedPipes.Validation.GroundCouplingAIT` | simulated | Instantiate | — | unattempted | timeout | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Examples.CheckValve` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Examples.FlowJunction` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Examples.HydraulicDiameter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Examples.Pipe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Examples.PlugFlowPipe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Examples.PlugFlowPipeDiscretized` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Fluid.FixedResistances.Examples.PressureDrop` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.FlowJunctionSteadyState` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.FlowJunctionSteadyStateNoPressureDrop` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.LosslessPipe` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PlugFlowPipes.Data.TestData` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.FixedResistances.Validation.PlugFlowPipes.FlowReversal` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PlugFlowPipes.MSLAIT` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PlugFlowPipes.MSLAIT2Nodes` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PlugFlowPipes.PlugFlowAIT` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PlugFlowPipes.PlugFlowULg` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PlugFlowPipes.TransportWaterAir` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PressureDropPartiallyTurbulent` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PressureDropsExplicit` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PressureDropsExplicitLinearized` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PressureDropsParallel` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.FixedResistances.Validation.PressureDropsSeries` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Aquifer.Examples.CoolingOffice` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Aquifer.Validation.NumberWells` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Aquifer.Validation.SimulationTest` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Examples.InternalHEXOneUTube` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Examples.InternalHEXTwoUTube` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Examples.InternalResistancesOneUTube` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Examples.InternalResistancesTwoUTube` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Functions.Validation.ConvectionResistanceCircularPipe` | simulated | Success | yes | sim_ok | success | high | 4 | 7.068e-17 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Functions.Validation.InternalResistancesOneUTube` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Functions.Validation.InternalResistancesOneUTubeNegative` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Functions.Validation.InternalResistancesTwoUTube` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Functions.Validation.InternalResistancesTwoUTubeNegative` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Functions.Validation.MultipoleThermalResistances_OneUTube` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.BaseClasses.Functions.Validation.MultipoleThermalResistances_TwoUTube` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.Examples.BoreholeDynamics` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.Examples.BoreholeOneUTube` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.Boreholes.Examples.BoreholeTwoUTube` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.LoadAggregation.Validation.AggregationCellTimes` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.LoadAggregation.Validation.AggregationWeightingFactors` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.LoadAggregation.Validation.CountAggregationCells` | simulated | Success | yes | sim_ok | success | high | 1 | 0.000e0 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.LoadAggregation.Validation.ShiftAggregationCells` | simulated | ToDae | — | unattempted | success | absent | — | — | ED020 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.LoadAggregation.Validation.TemperatureResponseMatrix` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.LoadAggregation.Validation.TemporalSuperposition` | simulated | Success | yes | sim_ok | success | high | 1 | 0.000e0 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.ClusterBoreholes_100boreholes` | simulated | Flatten | — | unattempted | success | absent | — | — | EF036 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.CylindricalHeatSource` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.CylindricalHeatSource_Integrand` | simulated | Success | yes | sim_ok | success | high | 5 | 2.425e-16 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.FiniteLineSource` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.FiniteLineSource_Equivalent` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.FiniteLineSource_Erfint` | simulated | Success | yes | sim_ok | success | deviation | 4 | 7.250e-1 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.FiniteLineSource_Integrand` | simulated | Success | yes | sim_ok | success | high | 2 | 6.913e-17 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.FiniteLineSource_Integrand_Equivalent` | simulated | Success | yes | sim_ok | success | high | 4 | 3.228e-16 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.FiniteLineSource_Integrand_Length` | simulated | Success | yes | sim_ok | success | high | 6 | 2.941e-16 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.FiniteLineSource_SteadyState` | simulated | Success | yes | sim_ok | success | high | 4 | 1.219e-15 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.GFunction_100boreholes` | simulated | Flatten | — | unattempted | success | absent | — | — | EF036 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.GFunction_1borehole_5meters` | simulated | Flatten | — | unattempted | success | absent | — | — | EF036 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.GFunction_SmallScaleValidation` | simulated | Flatten | — | unattempted | success | absent | — | — | EF036 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.InfiniteLineSource` | simulated | Success | yes | sim_ok | success | high | 6 | 2.076e-17 |  |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.ShaGFunction` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL001 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.ThermalResponseFactors.Validation.TimeGeometric` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.Validation.Analytic_20Years` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.Validation.Cylindrical` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.Validation.CylindricalSteadyState` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.Validation.FiniteDifference_1Week` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Geothermal.Borefields.BaseClasses.HeatTransfer.Validation.Measured_SmallScale` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Geothermal.Borefields.Examples.Borefields` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.Examples.RectangularBorefield` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.TOUGH.BaseClasses.Validation.GroundResponse` | simulated | ToDae | — | unattempted | error | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Borefields.TOUGH.Examples.Borefield` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.Validation.ConstantHeatInjection_100Boreholes` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Borefields.Validation.Sandbox` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Boreholes.BaseClasses.Examples.BoreholeSegment` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Boreholes.BaseClasses.Examples.ConvectionResistance` | simulated | Success | yes | sim_ok | success | high | 2 | 5.181e-17 |  |
| `Buildings.Fluid.Geothermal.Boreholes.BaseClasses.Examples.ExchangeValues` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Boreholes.BaseClasses.Examples.HexInternalElement` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.Boreholes.BaseClasses.Examples.SingleUTubeBoundaryCondition` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.Boreholes.BaseClasses.Examples.SingleUTubeResistances` | simulated | Success | yes | sim_ok | success | absent | — | — | comparator_failed |
| `Buildings.Fluid.Geothermal.Boreholes.Examples.UTube` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.BaseClasses.HeatTransfer.Validation.ShaKappa` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.BaseClasses.HeatTransfer.Validation.ShiftAggregationCells` | simulated | ToDae | — | unattempted | success | absent | — | — | ED020 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.BaseClasses.HeatTransfer.Validation.TemperatureResponseMatrix` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.BaseClasses.HeatTransfer.Validation.TemporalSuperposition` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Fluid.Geothermal.ZonedBorefields.Examples.SeriesConnectedZones` | simulated | Instantiate | — | unattempted | timeout | absent | — | — | EI028 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.Validation.FEFLOW.InletTemperaturePulse` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.Validation.FEFLOW.MassFlowRatePulse100` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.Validation.FEFLOW.MassFlowRatePulse50` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.Validation.FEFLOW.MassFlowRateStep100` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.Validation.SteadyStateBoreholeDynamics` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Fluid.Geothermal.ZonedBorefields.Validation.TransientBoreholeDynamics` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.BaseClasses.Examples.Convector` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.BaseClasses.Examples.DerivateCubicSpline` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.BaseClasses.Examples.ModificationFactor` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.Examples.CoolingAndHeating` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.Examples.CoolingOnly` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.Examples.HeatingOnly` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.Validation.NumberOfBeams` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ActiveBeams.Validation.NumberOfBeamsDynamics` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.EpsilonNTUZ` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.HACoilInside` | simulated | Success | yes | sim_ok | success | high | 5 | 1.309e-15 |  |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.HADryCoil` | simulated | Success | yes | sim_ok | success | high | 20 | 1.758e-14 |  |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.HANaturalCylinder` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EX002 |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.HexElementLatent` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.HexElementLatentLoop` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.HexElementSensible` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.MassExchange` | simulated | Success | yes | sim_ok | success | high | 16 | 8.064e-15 |  |
| `Buildings.Fluid.HeatExchangers.BaseClasses.Examples.RayleighNumber` | simulated | Success | yes | sim_ok | success | high | 11 | 2.926e-13 |  |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.BaseClasses.Characteristics.Validation.NormalizedPower` | simulated | Success | yes | sim_ok | success | high | 2 | 2.044e-17 |  |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.BaseClasses.Functions.Validation.EquivalentHeatCapacity` | simulated | Success | yes | sim_ok | success | high | 16 | 2.526e-15 |  |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Correlations.Examples.YorkCalc` | simulated | Success | yes | sim_ok | success | high | 3 | 6.028e-17 |  |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Examples.DryCooler` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Examples.FixedApproachDryBulb` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Examples.FixedApproachWetBulb` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Examples.Merkel` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Examples.YorkCalc` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Validation.MerkelEnergyPlus` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.CoolingTowers.Validation.MerkelNominal` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Examples.AirHeater_T` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.AirHeater_u` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.DryCoilCounterFlowMassFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Examples.DryCoilCounterFlowPControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.DryCoilDiscretized` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Examples.DryCoilDiscretizedPControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.DryCoilEffectivenessNTUMassFlow` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Examples.DryCoilEffectivenessNTUPControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.PlateHeatExchangerEffectivenessNTUPControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WaterCooler_T` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WaterHeater_T` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WaterHeater_u` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilCounterFlowMassFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilCounterFlowPControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilCounterFlowPIControlAutoTuning` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilCounterFlowPIControlAutoTuningFailure` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilCounterFlowPIDControlAutoTuning` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilDiscretizedMassFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilDiscretizedPControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Examples.WetCoilEffectivenessNTUMassFlow` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.RadiantSlabs.Examples.SingleCircuitMultipleCircuitEpsilonNTU` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.RadiantSlabs.Examples.SingleCircuitMultipleCircuitFiniteDifference` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.RadiantSlabs.Examples.StepResponseEpsilonNTU` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.RadiantSlabs.Examples.StepResponseFiniteDifference` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Radiators.Examples.RadiatorEN442_2` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.BaseClasses.Validation.VariableSpeedThermalWheels` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET004 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Latent.BaseClasses.Validation.Effectiveness` | simulated | Success | yes | sim_ok | success | high | 6 | 2.220e-17 |  |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Latent.BaseClasses.Validation.HeatExchangerWithInputEffectiveness` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Latent.Examples.SpaceCooling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Latent.Validation.BypassDampers` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Latent.Validation.SpeedControlled` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Sensible.BaseClasses.Validation.Effectiveness` | simulated | Success | yes | sim_ok | success | high | 5 | 2.220e-17 |  |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Sensible.BaseClasses.Validation.HeatExchangerWithInputEffectiveness` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Sensible.Examples.SpaceCooling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Sensible.Validation.BypassDampers` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.ThermalWheels.Sensible.Validation.SpeedControlled` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.ConstantEffectiveness` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.DryCoilEffectivenessNTU` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.EvaporatorCondenser` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.HeaterCooler_u` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatExchangers.Validation.PrescribedOutlet` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.PrescribedOutlet_dynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.WetCoilCounterFlowLowWaterFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI027 |
| `Buildings.Fluid.HeatExchangers.Validation.WetCoilDiscretizedInitialization` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.WetCoilDiscretizedInitializationPerfectGases` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.WetCoilEffectivenessNTU` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.WetCoilEffectivenessNTUCounterFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatExchangers.Validation.WetCoilEffectivenessNTUHeating` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.BaseClasses.Validation.EquationFitReversible` | simulated | Flatten | — | unattempted | success | absent | — | — | EF038 |
| `Buildings.Fluid.HeatPumps.Calibration.ScrollWaterToWater` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Compressors.BaseClasses.Validation.TemperatureProtection` | simulated | Success | yes | sim_ok | success | high | 11 | 1.898e-11 |  |
| `Buildings.Fluid.HeatPumps.Compressors.Validation.ReciprocatingCompressor` | simulated | Success | yes | sim_ok | success | high | 24 | 4.657e-10 |  |
| `Buildings.Fluid.HeatPumps.Compressors.Validation.ReciprocatingCompressor_ZeroInput` | simulated | Success | yes | sim_ok | success | high | 24 | 4.657e-10 |  |
| `Buildings.Fluid.HeatPumps.Compressors.Validation.ScrollCompressor` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EX002 |
| `Buildings.Fluid.HeatPumps.Compressors.Validation.ScrollCompressor_ZeroInput` | simulated | Success | yes | sim_ok | success | high | 25 | 4.657e-10 |  |
| `Buildings.Fluid.HeatPumps.Examples.Carnot_TCon` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Examples.Carnot_y` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Examples.EquationFitReversible` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Examples.EquationFitReversible_CoolingClosedLoop` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Examples.ScrollWaterToWater_OneRoomRadiator` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Controls.Safety.Examples.AntiFreeze` | simulated | Flatten | — | unattempted | success | absent | — | — | EF020 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Controls.Safety.Examples.MinimalFlowRate` | simulated | Flatten | — | unattempted | success | absent | — | — | EF020 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Controls.Safety.Examples.OnOff` | simulated | Flatten | — | unattempted | success | absent | — | — | EF020 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Controls.Safety.Examples.OperationalEnvelope` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI007 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Controls.Safety.Examples.Safety` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI007 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Examples.AirToWater2D_OneRoomRadiator` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Examples.CarnotWithLosses_OneRoomRadiator` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Examples.LargeScaleWaterToWater_OneRoomRadiator` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Examples.Modular_OneRoomRadiator` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Examples.TableData2DLoadDep` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Examples.TableData2DLoadDepSHC1And2` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Examples.TableData2DLoadDepSHC1Only` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HeatPumps.ModularReversible.RefrigerantCycle.BaseClasses.Validation.TableData2DLoadDep` | simulated | Flatten | — | unattempted | error | absent | — | — | EF004 |
| `Buildings.Fluid.HeatPumps.ModularReversible.RefrigerantCycle.BaseClasses.Validation.TableData2DLoadDepSHC` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Fluid.HeatPumps.ModularReversible.RefrigerantCycle.BaseClasses.Validation.TableData2DLoadDepSHCVariable` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Fluid.HeatPumps.ModularReversible.RefrigerantCycle.Frosting.Validation.WetterAfjei1997` | simulated | Flatten | — | unattempted | success | absent | — | — | EF020 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Validation.Comparative.Carnot_y` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Validation.Comparative.ConstantCarnotEffectiveness` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Validation.Comparative.TableData2D` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Validation.ConstantCarnotEffectiveness` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Validation.TableData2D` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.ModularReversible.Validation.TableData2DLoadDepSHC` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.Carnot_TCon_LimitedCapacity` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.Carnot_TCon_LowTemperature` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.Carnot_TCon_etaPL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.Carnot_TCon_reverseFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.Carnot_y_etaCar` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.Carnot_y_etaPL` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.EquationFitReversible_EnergyPlus` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.EquationFitReversible_ScalingFactor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ReciprocatingWaterToWater_Dynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ReciprocatingWaterToWater_ScalingFactor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ReciprocatingWaterToWater_Static` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ReciprocatingWaterToWater_VariableSpeed` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ScrollWaterToWater_Dynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ScrollWaterToWater_ScalingFactor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ScrollWaterToWater_Static` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ScrollWaterToWater_TemperatureProtection` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HeatPumps.Validation.ScrollWaterToWater_VariableSpeed` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Humidifiers.Examples.Humidifier_u` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Humidifiers.Validation.SprayAirWasher_X` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Humidifiers.Validation.SprayAirWasher_X_dynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Humidifiers.Validation.SteamHumidifier_X` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Humidifiers.Validation.SteamHumidifier_X_dynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.Decoupling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.DecouplingMixing` | simulation failed | Resolve | — | unattempted | timeout | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.DecouplingTemperature` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.DiversionOpenLoop` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.InjectionThreeWay` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.InjectionTwoWayCheckValve` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.InjectionTwoWayConstant` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.InjectionTwoWayConstantReturn` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.InjectionTwoWayVariable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.InjectionTwoWayVariableReturn` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.SingleMixing` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.ActiveNetworks.Examples.ThrottleOpenLoop` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.Controls.Validation.PIDWithOperatingMode` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.Examples.TwoWayOpenLoop` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.HydronicConfigurations.PassiveNetworks.Examples.DualMixing` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.PassiveNetworks.Examples.SingleMixing` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.HydronicConfigurations.PassiveNetworks.Examples.SingleMixingOpenLoop` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Interfaces.Examples.ConservationEquation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.ConservationEquationSensibleLatent` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.EightPortHeatMassExchanger` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.FourPortHeatMassExchanger` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.HeaterCooler_u` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.Humidifier_u` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.PrescribedOutlet` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.PrescribedOutlet_TSetOnly` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.PrescribedOutlet_Water` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.PrescribedOutlet_X_wSetOnly` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.ReverseFlowHumidifier` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.ReverseFlowMassExchanger` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Interfaces.Examples.StaticTwoPortConservationEquation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MassExchangers.Examples.ConstantEffectiveness` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MassExchangers.Validation.ConstantEffectivenessZeroFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MassExchangers.Validation.ConstantEffectivenessZeroFlowBothStreams` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.BaseClasses.Validation.MixingVolumeHeatMoisturePort` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.BaseClasses.Validation.MixingVolumeHeatPortAir` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.BaseClasses.Validation.MixingVolumeHeatPortWater` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Examples.MixingVolumeHeatConduction` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Examples.MixingVolumeMoistAir` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.MixingVolumes.Examples.MixingVolumePrescribedHeatFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.CoupledVolumesAir` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.CoupledVolumesGlycol47` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.CoupledVolumesSpecializedAirPerfectGas` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.CoupledVolumesSpecializedWaterConstantProperties_pT` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.CoupledVolumesSpecializedWaterTemperatureDependentDensity` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.CoupledVolumesWater` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MSLCombustionAir` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MSLFlueGasSixComponents` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MassAccumulation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolume` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeAdiabaticCooling` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeHeatReverseFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeHeatReverseFlowPrescribedHeatFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeInitialization` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeMFactor` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeMassFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeMoistureReverseFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeMoistureReverseFlowPrescribedHeatFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeSteadyStateMass` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeTraceSubstance` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeTraceSubstanceReverseFlow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeTraceSubstanceReverseFlowPrescribedHeatFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MixingVolumeZeroFlow` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MoistureMixingConservationDynamicBalance` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.MoistureMixingConservationSteadyState` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.TraceSubstanceConservationDynamicBalance` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.MixingVolumes.Validation.TraceSubstanceConservationSteadyState` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.BaseClasses.Validation.EulerComparison` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Movers.BaseClasses.Validation.EulerCurve` | simulated | Success | yes | sim_ok | success | high | 3 | 2.538e-16 |  |
| `Buildings.Fluid.Movers.BaseClasses.Validation.EulerReducedSpeed` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Movers.BaseClasses.Validation.FlowMachineInterface` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Movers.BaseClasses.Validation.HydraulicEfficiencyMethods` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Movers.BaseClasses.Validation.MotorEfficiencyMethods` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Movers.BaseClasses.Validation.NegativePressureOrFlow` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Movers.BaseClasses.Validation.PowerInterface` | simulated | Success | yes | sim_ok | success | high | 5 | 7.255e-18 |  |
| `Buildings.Fluid.Movers.BaseClasses.Validation.TotalEfficiencyMethods` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Fluid.Movers.Examples.ClosedLoop_y` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Movers.Examples.MoverContinuous` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Examples.MoverParameter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Examples.MoverStages` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Examples.PumpsParallel` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Examples.PumpsSeries` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Examples.SpeedControlled_y_pumpCurves` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Examples.StaticReset` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Movers.Preconfigured.Validation.ControlledFlowMachinePreconfigured` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.ComparePowerHydraulic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.ComparePowerInput` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.ComparePowerTotal` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.ControlledFlowMachine` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.ControlledFlowMachineDynamic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.FlowControlled_dp` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.FlowControlled_dpSystem` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.FlowControlled_m_flow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.PressureCurve` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.PumpCurveConstruction` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.PumpCurveDerivatives` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.Pump_stratos` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.Pump_y_stratos` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.SpeedControlled_y` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Movers.Validation.SpeedControlled_y_linear` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Conversions.Examples.To_VolumeFraction` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Fluid.Sensors.Examples.Density` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.EnthalpyFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.EntropyFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.HeatMeter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.MassFraction` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.MoistAirEnthalpyFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.PPM` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.Pressure` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.RelativeHumidity` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.SpecificEnthalpy` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.SpecificEntropy` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.TemperatureDryBulb` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.TemperatureWetBulb` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.TraceSubstances` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.Velocity` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sensors.Examples.VolumeFlowRate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.BaseClasses.Examples.ASHRAEHeatLoss` | simulated | Success | yes | sim_ok | success | high | 11 | 1.797e-15 |  |
| `Buildings.Fluid.SolarCollectors.BaseClasses.Examples.ASHRAESolarGain` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Fluid.SolarCollectors.BaseClasses.Examples.EN12975HeatLoss` | simulated | Success | yes | sim_ok | success | high | 11 | 1.267e-15 |  |
| `Buildings.Fluid.SolarCollectors.BaseClasses.Examples.EN12975SolarGain` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Fluid.SolarCollectors.Controls.BaseClasses.Examples.GCritCalc` | simulated | Success | yes | sim_ok | success | high | 5 | 1.803e-15 |  |
| `Buildings.Fluid.SolarCollectors.Controls.Examples.SolarPumpController` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Fluid.SolarCollectors.Examples.FlatPlate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Examples.FlatPlateShaCoeTrue` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Examples.FlatPlateTotalArea` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Examples.FlatPlateWithTank` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Examples.Tubular` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Validation.EN12975NPanels` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Validation.EN12975_Array` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Validation.EN12975_Series` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Validation.ExtremeAmbientConditions` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Validation.FlatPlate` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.SolarCollectors.Validation.FlatPlateNPanels` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.MassFlowSource_WeatherData` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.Outside` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.Outside_Cp` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.Outside_CpData` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.Outside_CpData_Angles` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.Outside_CpData_Specification` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.Outside_CpLowRise` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.PropertySource_T` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.PropertySource_h` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Examples.TraceSubstancesFlowSource` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Validation.Boundary` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Validation.BoundaryWithX_in` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Validation.BoundaryWithXi_in` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Sources.Validation.Outside_CpData_Directions` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.BaseClasses.Examples.IndirectTankHeatExchanger` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Fluid.Storage.Examples.ExpansionVessel` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Examples.Stratified` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Examples.StratifiedEnhancedInternalHex` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Examples.StratifiedUnloadAtMinimumTemperature` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Ice.BaseClasses.Examples.LMTDStar` | simulated | Success | yes | sim_ok | success | high | 5 | 3.168e-15 |  |
| `Buildings.Fluid.Storage.Ice.BaseClasses.Examples.NormalizedHeatFlowRate` | simulated | Success | yes | sim_ok | success | high | 11 | 1.000e-10 |  |
| `Buildings.Fluid.Storage.Ice.BaseClasses.Examples.QStar` | simulated | Success | yes | sim_ok | success | high | 3 | 1.326e-16 |  |
| `Buildings.Fluid.Storage.Ice.BaseClasses.Examples.StateOfCharge` | simulated | Success | yes | sim_ok | success | high | 9 | 4.793e-5 |  |
| `Buildings.Fluid.Storage.Ice.Validation.ExperimentNIST.Charging` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Ice.Validation.ExperimentNIST.Discharging1` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Ice.Validation.ExperimentNIST.Discharging2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Ice.Validation.ExperimentNIST.Discharging3` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Ice.Validation.Tank` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Validation.ExpansionVesselMassConservation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Validation.HeatExchangerDynamics` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Validation.HeatExchangerLocation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Validation.StratifiedLoadingUnloading` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Storage.Validation.StratifiedNonUniformInitial` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Fluid.Utilities.Examples.ExtendedPolynomialDerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 2 | 4.528e-6 |  |
| `Buildings.HeatTransfer.Conduction.BaseClasses.Examples.Temperature_u` | simulated | Success | yes | sim_ok | success | high | 6 | 1.604e-2 |  |
| `Buildings.HeatTransfer.Convection.Examples.Exterior` | simulated | Success | yes | sim_ok | success | high | 41 | 2.597e-16 |  |
| `Buildings.HeatTransfer.Convection.Examples.Interior` | simulated | Success | yes | sim_ok | success | high | 41 | 2.526e-15 |  |
| `Buildings.HeatTransfer.Convection.Validation.ZeroWindSpeed` | simulated | Success | yes | sim_ok | success | high | 41 | 7.793e-15 |  |
| `Buildings.HeatTransfer.Examples.ConductorInitialization` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.HeatTransfer.Examples.ConductorMultiLayer` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.HeatTransfer.Examples.ConductorMultiLayer2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.HeatTransfer.Examples.ConductorMultiLayer3` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.HeatTransfer.Examples.ConductorSingleLayer` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Examples.ConductorSingleLayer2` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Examples.ConductorSingleLayerCylinder` | simulated | Success | yes | sim_ok | success | high | 26 | 8.140e-3 |  |
| `Buildings.HeatTransfer.Examples.ConductorSingleLayerPCM` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Examples.ConductorSteadyStateTransient` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.HeatTransfer.Examples.ConductorStepResponse` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.HeatTransfer.Radiosity.Examples.OpaqueSurface` | simulated | Success | yes | sim_ok | success | high | 8 | 1.137e-13 |  |
| `Buildings.HeatTransfer.Radiosity.Examples.OutdoorRadiosity` | simulated | Success | yes | sim_ok | success | high | 9 | 2.109e-10 |  |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.AbsorbedRadiation` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET009 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.AbsorbedRadiationElectrochromic` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET009 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.CenterOfGlass` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.GasConvection` | simulated | Success | yes | sim_ok | success | high | 40 | 1.263e-15 |  |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.GlassLayer` | simulated | Success | yes | sim_ok | success | high | 74 | 7.247e-14 |  |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.InteriorConvection` | simulated | Success | yes | sim_ok | success | high | 12 | 6.207e-17 |  |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.Overhang` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.Shade` | simulated | Success | yes | sim_ok | success | high | 55 | 7.054e-12 |  |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.SideFins` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.TransmittedRadiation` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET009 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.WindowRadiation` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Examples.WindowRadiationElectrochromic` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.HeatTransfer.Windows.BaseClasses.Validation.HeatCapacityConstantShade` | simulated | Success | yes | sim_ok | success | high | 72 | 6.082e-5 |  |
| `Buildings.HeatTransfer.Windows.BaseClasses.Validation.HeatCapacityVariableShade` | simulated | Success | yes | sim_ok | success | high | 34 | 2.649e-17 |  |
| `Buildings.HeatTransfer.Windows.BaseClasses.Validation.HeatCapacityVariableShadeDT` | simulated | Success | yes | sim_ok | success | high | 34 | 2.449e-4 |  |
| `Buildings.HeatTransfer.Windows.Examples.BeamDepthInRoom` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Windows.Examples.BoundaryHeatTransfer` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.HeatTransfer.Windows.Examples.ElectrochromicWindow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.HeatTransfer.Windows.Examples.FixedShade` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Windows.Examples.Overhang` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Windows.Examples.SideFins` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.HeatTransfer.Windows.Examples.Window` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.HeatTransfer.Windows.Validation.WindowSteadyState` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Media.Antifreeze.Functions.Validation.EthyleneGlycolWater` | simulated | Success | yes | sim_ok | success | high | 9 | 3.351e-15 |  |
| `Buildings.Media.Antifreeze.Functions.Validation.PropyleneGlycolWater` | simulated | Success | yes | sim_ok | success | high | 9 | 5.720e-15 |  |
| `Buildings.Media.Antifreeze.Validation.EthyleneGlycolWater` | simulated | Success | yes | sim_ok | success | high | 37 | 5.963e-10 |  |
| `Buildings.Media.Antifreeze.Validation.PropyleneGlycolWater` | simulated | Success | yes | sim_ok | success | high | 37 | 7.363e-10 |  |
| `Buildings.Media.Conversions.Validation.PressureDrop_massFlowRate` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Media.Examples.AirDerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 12 | 1.219e-13 |  |
| `Buildings.Media.Examples.AirProperties` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Media.Examples.AirTemperatureEnthalpyInversion` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Media.Examples.PropyleneGlycolWaterDerivativeCheck` | simulated | ToDae | — | unattempted | success | absent | — | — | ED008 |
| `Buildings.Media.Examples.PropyleneGlycolWaterProperties` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Media.Examples.PropyleneGlycolWaterTemperatureEnthalpyInversion` | simulated | ToDae | — | unattempted | success | absent | — | — | ED008 |
| `Buildings.Media.Examples.SteamDerivativeCheck` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Media.Examples.SteamProperties` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Media.Examples.SteamSaturationConsistencyCheck` | simulated | Success | yes | sim_ok | success | high | 15 | 2.441e-14 |  |
| `Buildings.Media.Examples.SteamTemperatureEnthalpyInversion` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Media.Examples.WaterDerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 7 | 5.407e-14 |  |
| `Buildings.Media.Examples.WaterProperties` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Media.Examples.WaterTemperatureEnthalpyInversion` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Media.Refrigerants.Validation.R410A_dSpecificVolumeVap_pT` | simulated | Success | yes | sim_ok | success | high | 4 | 5.421e-20 |  |
| `Buildings.Media.Specialized.Air.Examples.PerfectGasDerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 7 | 4.189e-14 |  |
| `Buildings.Media.Specialized.Air.Examples.PerfectGasTemperatureEnthalpyInversion` | simulated | Success | yes | sim_ok | success | high | 4 | 0.000e0 |  |
| `Buildings.Media.Specialized.Water.Examples.TemperatureDependentDensityDerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 7 | 5.407e-14 |  |
| `Buildings.Media.Specialized.Water.Examples.TemperatureDependentDensityProperties` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Media.Specialized.Water.Examples.TemperatureDependentDensityTemperatureEnthalpyInversion` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Media.Specialized.Water.Examples.WaterProperties_pT` | simulated | Flatten | — | unattempted | success | absent | — | — | EF024 |
| `Buildings.Occupants.BaseClasses.Validation.BinaryVariableGeneration` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Occupants.BaseClasses.Validation.ExponentialVariableGeneration` | simulated | Success | yes | sim_ok | success | high | 2 | 1.315e-17 |  |
| `Buildings.Occupants.BaseClasses.Validation.Linear1D` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Occupants.BaseClasses.Validation.Logit1D` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Occupants.BaseClasses.Validation.Logit1DQuadratic` | simulated | Success | yes | sim_ok | success | high | 2 | 4.334e-17 |  |
| `Buildings.Occupants.BaseClasses.Validation.Logit2D` | simulated | Success | yes | sim_ok | success | high | 3 | 2.085e-17 |  |
| `Buildings.Occupants.BaseClasses.Validation.Weibull1DOFF` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Occupants.BaseClasses.Validation.Weibull1DON` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Occupants.BaseClasses.Validation.WeibullVariableGeneration` | simulated | Success | yes | sim_ok | success | high | 2 | 1.615e-16 |  |
| `Buildings.Occupants.Office.Blinds.Validation.Haldi2008BlindsTIn` | simulated | Success | yes | sim_ok | success | high | 6 | 1.023e-15 |  |
| `Buildings.Occupants.Office.Blinds.Validation.Haldi2008BlindsTOut` | simulated | Success | yes | sim_ok | success | high | 6 | 1.023e-15 |  |
| `Buildings.Occupants.Office.Blinds.Validation.Inkarojrit2008BlindsSolarIntensity` | simulated | Success | yes | sim_ok | success | high | 6 | 2.011e-16 |  |
| `Buildings.Occupants.Office.Blinds.Validation.Newsham1994BlindsSolarIntensity` | simulated | Success | yes | sim_ok | success | high | 5 | 2.011e-16 |  |
| `Buildings.Occupants.Office.Blinds.Validation.Zhang2012BlindsSolarAltitude` | simulated | Success | yes | sim_ok | success | high | 7 | 2.388e-16 |  |
| `Buildings.Occupants.Office.Blinds.Validation.Zhang2012BlindsSolarIntensity` | simulated | Success | yes | sim_ok | success | high | 7 | 2.011e-16 |  |
| `Buildings.Occupants.Office.Lighting.Validation.Gunay2016Light` | simulated | Success | yes | sim_ok | success | high | 7 | 9.091e-2 |  |
| `Buildings.Occupants.Office.Lighting.Validation.Hunt1979Light` | simulated | Success | yes | sim_ok | success | high | 6 | 6.250e-2 |  |
| `Buildings.Occupants.Office.Lighting.Validation.Love1998Light1` | simulated | Success | yes | sim_ok | success | high | 6 | 3.335e-10 |  |
| `Buildings.Occupants.Office.Lighting.Validation.Love1998Light2` | simulated | Success | yes | sim_ok | success | high | 6 | 3.335e-10 |  |
| `Buildings.Occupants.Office.Lighting.Validation.Reinhart2003Light` | simulated | Success | yes | sim_ok | success | high | 7 | 1.176e-1 |  |
| `Buildings.Occupants.Office.Occupancy.Validation.Wang2005Occupancy` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Haldi2008WindowsTIn` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Haldi2008WindowsTOut` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Haldi2009WindowsTInTout` | simulated | Success | yes | sim_ok | success | high | 9 | 5.000e-11 |  |
| `Buildings.Occupants.Office.Windows.Validation.Herkel2008WindowsCompletelyOpen` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Herkel2008WindowsSmall` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Herkel2008WindowsTiltedOpen` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Rijal2007WindowsTInTOutTComf` | simulated | Success | yes | sim_ok | success | high | 10 | 5.000e-11 |  |
| `Buildings.Occupants.Office.Windows.Validation.Yun2008WindowsTIn` | simulated | Success | yes | sim_ok | success | high | 7 | 1.023e-15 |  |
| `Buildings.Occupants.Office.Windows.Validation.Yun2008WindowsTOut` | simulated | Success | yes | sim_ok | success | high | 7 | 1.023e-15 |  |
| `Buildings.Occupants.Office.Windows.Validation.Zhang2012WindowsAll` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Zhang2012WindowsEast` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Zhang2012WindowsNorth` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Zhang2012WindowsSouth` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Office.Windows.Validation.Zhang2012WindowsWest` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Residential.AirConditioning.Validation.Ren2014ACBedroom` | simulated | Success | yes | sim_ok | success | high | 7 | 1.417e-15 |  |
| `Buildings.Occupants.Residential.AirConditioning.Validation.Ren2014ACLivingroom` | simulated | Success | yes | sim_ok | success | high | 7 | 1.417e-15 |  |
| `Buildings.Occupants.Residential.Heating.Validation.Nicol2001HeatingEU` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Residential.Heating.Validation.Nicol2001HeatingPakistan` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Residential.Heating.Validation.Nicol2001HeatingUK` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Residential.Windows.Validation.Nicol2001WindowsEU` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Residential.Windows.Validation.Nicol2001WindowsPakistan` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Occupants.Residential.Windows.Validation.Nicol2001WindowsUK` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Templates.AirHandlersFans.Validation.VAVMultiZone` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Components.Controls.Validation.MultipleCommands` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Components.Controls.Validation.StatusEmulator` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Components.Validation.ChillersCompression` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.Coils` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.CoolersCoolingTower` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.Dampers` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.Fans` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.HeatPumps` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.PumpMultipleRecord` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Templates.Components.Validation.Pumps` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI028 |
| `Buildings.Templates.Components.Validation.Routing` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.Sensors` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Components.Validation.Tanks` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Templates.Components.Validation.Valves` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Plants.Chillers.Components.Validation.ChillerGroupAirCooled` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Chillers.Components.Validation.ChillerGroupWaterCooled` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Chillers.Components.Validation.ChillersToPrimaryPumpsParallel` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.Chillers.Components.Validation.ChillersToPrimaryPumpsSeries` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Templates.Plants.Chillers.Components.Validation.CoolerGroupCoolingTower` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.Chillers.Components.Validation.Economizers` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.Chillers.Validation.AirCooled` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Chillers.Validation.WaterCooled` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.Enabling.Validation.Enable` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Subsequences.Validation.AssertMinimumRuntime` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Subsequences.Validation.EquipmentAvailability` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Subsequences.Validation.EventSequencingMultiple` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Subsequences.Validation.EventSequencingSingle` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Subsequences.Validation.RoutingPrimaryPumpStatus` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Subsequences.Validation.SelectModeState` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Validation.AirToWaterReversibleHeatRecovery` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.HeatPumps.Validation.AirToWaterReversiblePolyvalent` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.HeatRecoveryChillers.Validation.EnableAndModeControl` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Templates.Plants.Controls.MinimumFlow.Validation.Controller` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.MinimumFlow.Validation.ControllerHeatPumps` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.MinimumFlow.Validation.Setpoint` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.PolyvalentHeatPumps.Validation.AssertMinimumRuntime` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.PolyvalentHeatPumps.Validation.ExtractStagingMatrix` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET004 |
| `Buildings.Templates.Plants.Controls.PolyvalentHeatPumps.Validation.ModeAlternation` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.Pumps.Generic.Validation.ControlDifferentialPressure` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.Pumps.Generic.Validation.ResetLocalDifferentialPressure` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.Pumps.Generic.Validation.StagingHeadered` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.Pumps.Generic.Validation.StagingHeaderedDeltaP` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.Pumps.Primary.Validation.DisableDedicated` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Plants.Controls.Pumps.Primary.Validation.EnableLeadHeadered` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Plants.Controls.Pumps.Primary.Validation.VariableSpeedWithHeatPumps` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Templates.Plants.Controls.Setpoints.Validation.PlantReset` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.StagingRotation.BaseClasses.Validation.RemoveFromStagingOrder` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.StagingRotation.BaseClasses.Validation.SelectEquipmentAtStage` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET009 |
| `Buildings.Templates.Plants.Controls.StagingRotation.BaseClasses.Validation.SelectSortedAvailable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.EquipmentEnable` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.FailsafeCondition` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.LoadAverage` | simulated | Success | yes | sim_ok | success | high | 31 | 4.904e-7 |  |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.SortRuntime` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.SortRuntimeG36` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.StageAvailability` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET000 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.StageChangeCommand` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.StageChangeCommandPolyvalent` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.StagingRotation.Validation.StageCompletion` | simulated | Flatten | — | unattempted | success | absent | — | — | EF010 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.ConcatenateLogical` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.ConcatenateParameterLogical` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.ConcatenateSelectLogical` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.CountTrue` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.FirstTrueIndex` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.HoldReal` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.LastTrueIndex` | simulated | Success | yes | sim_ok | success | high | 70 | 0.000e0 |  |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.MultiMaxInteger` | simulated | Success | yes | sim_ok | success | high | 12 | 0.000e0 |  |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.MultiMinInteger` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.PlaceholderInteger` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.PlaceholderLogical` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.PlaceholderReal` | simulated | ToDae | — | unattempted | success | absent | — | — | ED018 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.StageIndex` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.Controls.Utilities.Validation.TrueArrayConditional` | simulated | Resolve | — | unattempted | success | absent | — | — | ER007 |
| `Buildings.Templates.Plants.HeatPumps.Components.Validation.HeatPumpGroupAirToWater` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.HeatPumps.Components.Validation.HeatPumpGroupAirToWaterPolyvalent` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.HeatPumps.Components.Validation.HeatRecoveryChiller` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.HeatPumps.Components.Validation.PumpsPrimaryDedicated` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.HeatPumps.Components.Validation.PumpsPrimaryDedicatedPolyvalent` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.HeatPumps.Components.Validation.ValvesIsolation` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.HeatPumps.Components.Validation.ValvesIsolationPolyvalent` | compile failed | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.Templates.Plants.HeatPumps.Validation.AirToWaterPolyvalent` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Plants.HeatPumps.Validation.AirToWaterReversibleHeatRecovery` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.Plants.HeatPumps.Validation.AirToWaterReversiblePolyvalent` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.ZoneEquipment.Validation.VAVBoxCoolingOnly` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.Templates.ZoneEquipment.Validation.VAVBoxReheat` | compile failed | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.BaseClasses.Examples.HeatGain` | simulated | Success | yes | sim_ok | success | high | 3 | 0.000e0 |  |
| `Buildings.ThermalZones.Detailed.BaseClasses.Examples.InfraredRadiationExchange` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI035 |
| `Buildings.ThermalZones.Detailed.BaseClasses.Examples.InfraredRadiationGainDistribution` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET002 |
| `Buildings.ThermalZones.Detailed.BaseClasses.Examples.MixedAirHeatMassBalance` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.BaseClasses.Examples.RadiationTemperature` | simulated | Typecheck | — | unattempted | success | absent | — | — | ET002 |
| `Buildings.ThermalZones.Detailed.Constructions.Examples.ExteriorWall` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.ThermalZones.Detailed.Constructions.Examples.ExteriorWallTwoWindows` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.ThermalZones.Detailed.Constructions.Examples.ExteriorWallWithWindow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.ThermalZones.Detailed.Examples.Controls.Validation.ElectrochromicWindow` | simulated | Success | yes | sim_ok | success | high | 5 | 2.833e-10 |  |
| `Buildings.ThermalZones.Detailed.Examples.ElectroChromicWindow` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.ForcedConvection` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.NaturalConvectionWithControl` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.RoomOnlyConstructionBoundary` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.RoomOnlyExteriorWallNoWindow` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.RoomOnlySurfaceBoundary` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.Tutorial.MixedConvection` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.Tutorial.NaturalConvection` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI006 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.WindowWithShade` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.ThermalZones.Detailed.Examples.FFD.WindowWithoutShade` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.ThermalZones.Detailed.Examples.MixedAirCO2` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Examples.MixedAirFreeResponse` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.FLEXLAB.Rooms.Examples.X3AWithRadiantFloor` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.FLEXLAB.Rooms.Examples.X3BWithRadiantFloor` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.FLEXLAB.Rooms.Examples.X3WithRadiantFloor` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case600` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case600FF` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case610` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case620` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case630` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case640` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case650` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case650FF` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case660` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case670` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case680` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case680FF` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case685` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases6xx.Case695` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case900` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case900FF` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case910` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case920` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case930` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case940` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case950` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case950FF` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case960` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case980` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case980FF` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case985` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.BESTEST.Cases9xx.Case995` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.Initialization.MixedAir` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.LBNL_71T.RoomB.ElectroChromicWindow` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.MixedAirFreeResponseSteadyState` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.RoomCapacityMultiplier` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.SingleZoneFloorWithHeating` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.OnlyConstructionBoundary` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.OnlyExteriorWallNoWindow` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.OnlyExteriorWallWithWindow` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.OnlyExteriorWallWithWindowExteriorShade` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.OnlyExteriorWallWithWindowInteriorShade` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.OnlyPartition` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.OnlySurfaceBoundary` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.SampledModel.OnlyConstructionBoundary` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.SampledModel.OnlyExteriorWallNoWindow` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.SampledModel.OnlyExteriorWallWithWindow` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.SampledModel.OnlyExteriorWallWithWindowExteriorShade` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.SampledModel.OnlyExteriorWallWithWindowInteriorShade` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.SampledModel.OnlyPartition` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.Detailed.Validation.TestConditionalConstructions.SampledModel.OnlySurfaceBoundary` | simulated | Resolve | — | unattempted | success | absent | — | — | ER002 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.BaseClasses.Validation.FMUZoneAdapterZones1` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.BaseClasses.Validation.FMUZoneAdapterZones2` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.BaseClasses.Validation.FMUZoneAdapterZones3` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.AirHeating` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.AirHeating_Autosizing` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.EquipmentSchedule` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.HeatPumpRadiantHeatingGroundHeatTransfer` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.LightsControl` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.RadiantHeatingCooling_TRoom` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.RadiantHeatingCooling_TSurface` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.Radiator` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.ShadeControl` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SingleFamilyHouse.Unconditioned` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.ASHRAE2006Spring` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.ASHRAE2006Summer` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.ASHRAE2006Summer_Autosizing` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.ASHRAE2006Winter` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.ASHRAE2006Winter_Autosizing` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.Guideline36Spring` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.Guideline36Summer` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.Guideline36Summer_Autosizing` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.Guideline36Winter` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.Guideline36Winter_Autosizing` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.IdealHeatingCoolingSpring` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.IdealHeatingCoolingSummer` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.IdealHeatingCoolingSummer_Autosizing` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.IdealHeatingCoolingWinter` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.IdealHeatingCoolingWinter_Autosizing` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Examples.SmallOffice.Unconditioned` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.MultipleBuildings.ThreeZonesTwoBuildings` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.MultipleBuildings.TwoIdenticalOneZoneBuildings` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.MultipleBuildings.TwoIdenticalTwoZoneBuildings` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.OutputVariable.NoOutputVariable` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.OutputVariable.OneEnvironmentOutputVariable` | simulated | Flatten | — | unattempted | error | absent | — | — | EF004 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.OutputVariable.OneZoneOneOutputVariable` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.OutputVariable.OneZoneOneOutputVariableSummer` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.OutputVariable.OneZoneOutputVariable` | simulated | Flatten | — | unattempted | error | absent | — | — | EF004 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.OutputVariable.OneZoneTwoDifferentOutputVariables` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.OutputVariable.OneZoneTwoIdenticalOutputVariables` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.RunPeriod.NegativeStartTime` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.RunPeriod.StartDayOfYear` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.Schedule.EquipmentScheduleOutputVariable` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.SurfaceComparison.BaseClasses.ReferenceSurfaces` | simulated | Flatten | — | unattempted | error | absent | — | — | EF004 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.SurfaceComparison.SurfaceComparison` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI004 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.Infiltration` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.InternalGain` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.OneZoneCompareZoneTemperatureOutput` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.OneZoneOneYear` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.RefBldgSmallOffice` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.TwoIdenticalZones` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.ZoneCapacitanceMultiplier` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ThermalZone.ZoneTemperatureInitialization` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ZoneSurface.OneZoneConstantFloorTemperature` | simulated | Instantiate | — | unattempted | error | absent | — | — | EI032 |
| `Buildings.ThermalZones.EnergyPlus_24_2_0.Validation.ZoneSurface.OneZoneControlledFloorTemperature` | simulated | Resolve | — | unattempted | error | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Examples.FreeFloating` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.ThermalZones.ISO13790.Examples.FreeFloatingHVAC` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ISO13790.Examples.HeatingCooling` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Examples.HeatingCoolingHVAC` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case600` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case600FF` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case610` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case620` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case630` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case640` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case650` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case650FF` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case660` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case670` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case680` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case680FF` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case685` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases6xx.Case695` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case900` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case900FF` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case910` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case920` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case930` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case940` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case950` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case950FF` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case980` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case980FF` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case985` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ISO13790.Validation.BESTEST.Cases9xx.Case995` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ReducedOrder.Examples.SimpleRoomFourElements` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Examples.SimpleRoomFourElementsTraceSubstance` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Examples.SimpleRoomOneElement` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Examples.SimpleRoomThreeElements` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Examples.SimpleRoomTwoElements` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Examples.SimpleRoomTwoElementsNonConstantTGround` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.RoomSteadyState` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.RoomWithLatentGain` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.RoomWithoutLatentGain` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase1` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase10` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase11` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase12` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase2` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase3` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase4` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase5` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase6` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase7` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase8` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.ThermalZones.ReducedOrder.Validation.VDI6007.TestCase9` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI032 |
| `Buildings.Utilities.Clustering.Validation.KMeans_1d` | simulated | Flatten | — | unattempted | success | absent | — | — | EF036 |
| `Buildings.Utilities.Clustering.Validation.KMeans_2d` | simulated | Flatten | — | unattempted | success | absent | — | — | EF036 |
| `Buildings.Utilities.Comfort.Examples.Fanger` | simulated | Success | yes | sim_ok | success | high | 25 | 1.038e-12 |  |
| `Buildings.Utilities.Comfort.Validation.FangerCBE` | simulated | Success | yes | sim_ok | success | high | 24 | 1.219e-9 |  |
| `Buildings.Utilities.Cryptographics.Validation.SHA1` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL001 |
| `Buildings.Utilities.Diagnostics.Validation.CheckEquality` | simulated | Success | yes | sim_ok | success | high | 5 | 2.163e-16 |  |
| `Buildings.Utilities.IO.Files.Examples.CSVReader` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Utilities.IO.Files.Examples.CSVWriter` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Utilities.IO.Files.Examples.JSONWriter` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Utilities.IO.Files.Examples.Printer` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Utilities.IO.Files.Examples.WeeklySchedule` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Utilities.IO.Files.Examples.WeeklySchedule7to19` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Utilities.IO.Files.Validation.WeeklyScheduleWindowsLineEndings` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Utilities.IO.Files.WeeklySchedule` | simulated | Flatten | — | unattempted | success | absent | — | — | EF004 |
| `Buildings.Utilities.IO.Python_3_12.Examples.KalmanFilter` | simulated | ToDae | — | unattempted | error | absent | — | — | ED019 |
| `Buildings.Utilities.IO.Python_3_12.Examples.SimpleRoom` | simulated | ToDae | — | unattempted | error | absent | — | — | ED019 |
| `Buildings.Utilities.IO.Python_3_12.Functions.Examples.Exchange` | simulated | ToDae | — | unattempted | error | absent | — | — | ED013 |
| `Buildings.Utilities.IO.Python_3_12.Functions.Examples.ExchangeWithPassPythonObject` | simulated | ToDae | — | unattempted | error | absent | — | — | ED019 |
| `Buildings.Utilities.IO.SignalExchange.Examples.FirstOrder` | simulated | Success | yes | sim_ok | success | high | 48 | 4.688e-6 |  |
| `Buildings.Utilities.IO.SignalExchange.Examples.WeatherStation` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Utilities.Math.Examples.Average` | simulated | Success | yes | sim_ok | success | high | 9 | 5.823e-17 |  |
| `Buildings.Utilities.Math.Examples.BesselJ0` | simulated | Success | yes | sim_ok | success | high | 3 | 5.158e-17 |  |
| `Buildings.Utilities.Math.Examples.BesselJ1` | simulated | Success | yes | sim_ok | success | high | 3 | 6.376e-17 |  |
| `Buildings.Utilities.Math.Examples.BesselY0` | simulated | Success | yes | sim_ok | success | high | 3 | 1.830e-16 |  |
| `Buildings.Utilities.Math.Examples.BesselY1` | simulated | Success | yes | sim_ok | success | high | 3 | 2.344e-16 |  |
| `Buildings.Utilities.Math.Examples.Bicubic` | simulated | Success | yes | sim_ok | success | high | 15 | 4.293e-17 |  |
| `Buildings.Utilities.Math.Examples.Binomial` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Utilities.Math.Examples.Biquadratic` | simulated | Success | yes | sim_ok | success | high | 5 | 4.293e-17 |  |
| `Buildings.Utilities.Math.Examples.BooleanReplicator` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Examples.ExponentialIntegralE1` | simulated | Success | yes | sim_ok | success | high | 3 | 3.706e-17 |  |
| `Buildings.Utilities.Math.Examples.Factorial` | simulated | Success | yes | sim_ok | success | high | 5 | 4.083e-16 |  |
| `Buildings.Utilities.Math.Examples.FallingFactorial` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Utilities.Math.Examples.IntegerReplicator` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Examples.IntegratorWithReset` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Utilities.Math.Examples.Interpolate` | simulated | Success | yes | sim_ok | success | high | 3 | 1.513e-17 |  |
| `Buildings.Utilities.Math.Examples.InverseXRegularized` | simulated | Success | yes | sim_ok | success | high | 3 | 5.400e-17 |  |
| `Buildings.Utilities.Math.Examples.Polynomial` | simulated | Success | yes | sim_ok | success | high | 3 | 4.268e-17 |  |
| `Buildings.Utilities.Math.Examples.PowerLinearized` | simulated | Success | yes | sim_ok | success | high | 3 | 1.001e-17 |  |
| `Buildings.Utilities.Math.Examples.QuadraticLinear` | simulated | Success | yes | sim_ok | success | high | 5 | 2.388e-17 |  |
| `Buildings.Utilities.Math.Examples.RegNonZeroPower` | simulated | Success | yes | sim_ok | success | high | 3 | 1.415e-17 |  |
| `Buildings.Utilities.Math.Examples.SmoothBlocks` | simulated | Success | yes | sim_ok | success | high | 18 | 8.356e-17 |  |
| `Buildings.Utilities.Math.Examples.SmoothExponential` | simulated | Success | yes | sim_ok | success | high | 3 | 3.712e-17 |  |
| `Buildings.Utilities.Math.Examples.SmoothHeaviside` | simulated | Success | yes | sim_ok | success | high | 3 | 5.869e-18 |  |
| `Buildings.Utilities.Math.Examples.SmoothLimit` | simulated | Success | yes | sim_ok | success | high | 3 | 8.356e-17 |  |
| `Buildings.Utilities.Math.Examples.SmoothMin` | simulated | Success | yes | sim_ok | success | high | 5 | 7.556e-18 |  |
| `Buildings.Utilities.Math.Examples.Splice` | simulated | Success | yes | sim_ok | success | high | 3 | 1.228e-17 |  |
| `Buildings.Utilities.Math.Examples.VectorFunctions` | simulated | Success | yes | sim_ok | success | high | 15 | 4.356e-16 |  |
| `Buildings.Utilities.Math.Functions.Examples.BesselJ0` | simulated | Success | yes | sim_ok | success | high | 1 | 4.123e-17 |  |
| `Buildings.Utilities.Math.Functions.Examples.BesselJ1` | simulated | Success | yes | sim_ok | success | high | 1 | 5.626e-17 |  |
| `Buildings.Utilities.Math.Functions.Examples.BesselY0` | simulated | Success | yes | sim_ok | success | high | 1 | 1.803e-16 |  |
| `Buildings.Utilities.Math.Functions.Examples.BesselY1` | simulated | Success | yes | sim_ok | success | high | 1 | 2.252e-16 |  |
| `Buildings.Utilities.Math.Functions.Examples.Binomial` | simulated | ToDae | — | unattempted | success | absent | — | — | ED019 |
| `Buildings.Utilities.Math.Functions.Examples.CubicHermite` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Utilities.Math.Functions.Examples.ExponentialIntegralE1` | simulated | Success | yes | sim_ok | success | high | 1 | 3.751e-17 |  |
| `Buildings.Utilities.Math.Functions.Examples.Factorial` | simulated | Success | yes | sim_ok | success | high | 2 | 0.000e0 |  |
| `Buildings.Utilities.Math.Functions.Examples.FallingFactorial` | simulated | ToDae | — | unattempted | success | absent | — | — | ED020 |
| `Buildings.Utilities.Math.Functions.Examples.Interpolate` | simulated | Success | yes | sim_ok | success | high | 2 | 1.051e-5 |  |
| `Buildings.Utilities.Math.Functions.Examples.InverseXDerivativeCheck` | simulated | Success | yes | sim_ok | success | deviation | 4 | 2.329e-1 |  |
| `Buildings.Utilities.Math.Functions.Examples.InverseXDerivative_2_Check` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Functions.Examples.InverseXRegularized` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Functions.Examples.IsMonotonic` | simulated | Success | yes | sim_ok | success | high | 21 | 0.000e0 |  |
| `Buildings.Utilities.Math.Functions.Examples.Polynomial` | simulated | Success | yes | sim_ok | success | high | 1 | 1.673e-17 |  |
| `Buildings.Utilities.Math.Functions.Examples.PowerLinearized` | simulated | Success | yes | sim_ok | success | high | 3 | 4.742e-7 |  |
| `Buildings.Utilities.Math.Functions.Examples.QuinticHermite` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Functions.Examples.RegNonZeroPower` | simulated | Success | yes | sim_ok | success | high | 1 | 2.168e-17 |  |
| `Buildings.Utilities.Math.Functions.Examples.RegNonZeroPowerDerivativeCheck` | simulated | Success | yes | sim_ok | success | high | 2 | 7.125e-8 |  |
| `Buildings.Utilities.Math.Functions.Examples.RegNonZeroPowerDerivative_2_Check` | simulated | Success | yes | sim_ok | success | near | 7 | 7.537e-2 |  |
| `Buildings.Utilities.Math.Functions.Examples.RegStep` | simulated | Success | yes | sim_ok | success | high | 1 | 2.220e-19 |  |
| `Buildings.Utilities.Math.Functions.Examples.Round` | simulated | Success | yes | sim_ok | success | high | 5 | 2.776e-17 |  |
| `Buildings.Utilities.Math.Functions.Examples.SmoothExponentialDerivativeCheck` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Functions.Examples.SmoothHeavisideDerivatives` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Functions.Examples.SmoothInterpolation` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Utilities.Math.Functions.Examples.SpliceFunction` | simulated | Success | yes | sim_ok | success | high | 1 | 1.172e-17 |  |
| `Buildings.Utilities.Math.Functions.Examples.SpliceFunctionDerivativeCheck` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EL005 |
| `Buildings.Utilities.Math.Functions.Examples.TrapezoidalIntegration` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Utilities.Plotters.Examples.BaseClasses.Validation.CoolingCoilValve` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Utilities.Plotters.Examples.ControlsVerification_CoolingCoilValve` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Utilities.Plotters.Examples.Scatter` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Plotters.Examples.SingleZoneVAV` | simulated | Resolve | — | unattempted | success | absent | — | — | ER070 |
| `Buildings.Utilities.Plotters.Examples.SingleZoneVAVSupply_u` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Plotters.Examples.TimeSeries` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Plotters.Validation.PlotterActivationAlwaysOn` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Plotters.Validation.PlotterActivationGlobalInput` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Plotters.Validation.PlotterActivationGlobalInputFirstOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Plotters.Validation.PlotterActivationLocalInput` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Plotters.Validation.PlotterActivationLocalInputFirstOff` | simulated | Instantiate | — | unattempted | success | absent | — | — | EI004 |
| `Buildings.Utilities.Psychrometrics.Examples.Density_pTX` | simulated | Success | yes | sim_ok | success | high | 5 | 6.741e-15 |  |
| `Buildings.Utilities.Psychrometrics.Examples.DewPointTemperature` | simulated | Success | yes | sim_ok | success | high | 8 | 7.696e-11 |  |
| `Buildings.Utilities.Psychrometrics.Examples.HumidityRatioPressure` | simulated | Success | yes | sim_ok | success | high | 12 | 1.309e-16 |  |
| `Buildings.Utilities.Psychrometrics.Examples.MassFraction_pTphi` | simulated | Success | yes | sim_ok | success | high | 10 | 1.270e-15 |  |
| `Buildings.Utilities.Psychrometrics.Examples.Phi_pTX` | simulated | Success | yes | sim_ok | success | high | 5 | 1.263e-15 |  |
| `Buildings.Utilities.Psychrometrics.Examples.SaturationPressure` | simulated | Success | yes | sim_ok | success | high | 3 | 7.000e-17 |  |
| `Buildings.Utilities.Psychrometrics.Examples.SaturationPressureLiquid` | simulated | Success | yes | sim_ok | success | high | 3 | 2.526e-16 |  |
| `Buildings.Utilities.Psychrometrics.Examples.SublimationPressureIce` | simulated | Success | yes | sim_ok | success | high | 3 | 1.496e-16 |  |
| `Buildings.Utilities.Psychrometrics.Examples.TWetBul_TDryBulPhi` | simulated | Success | yes | sim_ok | success | high | 10 | 5.501e-14 |  |
| `Buildings.Utilities.Psychrometrics.Examples.TWetBul_TDryBulXi` | simulated | Success | yes | sim_ok | success | high | 8 | 4.769e-11 |  |
| `Buildings.Utilities.Psychrometrics.Examples.TotalAirDryAir` | simulated | Success | yes | sim_ok | success | high | 8 | 2.461e-17 |  |
| `Buildings.Utilities.Psychrometrics.Functions.BaseClasses.Examples.DewPointTemperatureDerivativeCheck` | simulated | Success | yes | sim_ok | success | near | 4 | 5.638e-2 |  |
| `Buildings.Utilities.Psychrometrics.Functions.BaseClasses.Examples.DewPointTemperatureDerivativeCheck_amb` | simulated | Success | yes | sim_ok | success | near | 4 | 1.008e-1 |  |
| `Buildings.Utilities.Psychrometrics.Functions.BaseClasses.Examples.InverseDewPointTemperatureDerivativeCheck_amb` | simulated | Success | yes | sim_ok | success | deviation | 4 | 6.746e-1 |  |
| `Buildings.Utilities.Psychrometrics.Functions.BaseClasses.Examples.SaturationPressureDerivativeCheck` | simulated | Success | yes | sim_ok | success | deviation | 4 | 7.654e-1 |  |
| `Buildings.Utilities.Psychrometrics.Functions.BaseClasses.Examples.WaterVaporPressureDerivativeCheck` | simulated | Success | yes | sim_ok | success | deviation | 5 | 2.144e-1 |  |
| `Buildings.Utilities.Psychrometrics.Functions.Examples.Density_pTX` | simulated | Success | yes | sim_ok | success | high | 3 | 1.042e-14 |  |
| `Buildings.Utilities.Psychrometrics.Functions.Examples.SaturationPressure` | simulated | Success | yes | sim_ok | success | high | 2 | 9.138e-17 |  |
| `Buildings.Utilities.Psychrometrics.Functions.Examples.X_pSatpphi` | simulated | Success | yes | sim_ok | success | high | 3 | 4.547e-13 |  |
| `Buildings.Utilities.Psychrometrics.Functions.Examples.pW_TDewPoi` | simulated | Success | yes | sim_ok | success | high | 4 | 1.592e-8 |  |
| `Buildings.Utilities.Psychrometrics.Functions.Examples.pW_TDewPoi_comparison` | simulated | Success | yes | sim_solver_fail | success | absent | — | — | EX002 |
| `Buildings.Utilities.Psychrometrics.Functions.Examples.pW_X` | simulated | Success | yes | sim_ok | success | high | 4 | 7.494e-11 |  |
| `Buildings.Utilities.Psychrometrics.Functions.Examples.phi_pTX` | simulated | Success | yes | sim_ok | success | high | 4 | 2.567e-15 |  |
| `Buildings.Utilities.Time.Examples.CalendarTime` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Utilities.Time.Examples.ModelTime` | simulated | Success | yes | sim_ok | success | high | 1 | 0.000e0 |  |
| `Buildings.Utilities.Time.Validation.CalendarTimeMonths` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Utilities.Time.Validation.CalendarTimeMonthsMinus` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
| `Buildings.Utilities.Time.Validation.CalendarTimeMonthsPlus` | simulated | ToDae | — | unattempted | success | absent | — | — | ED013 |
