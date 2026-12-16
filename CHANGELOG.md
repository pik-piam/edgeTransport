
# Changelog

All notable changes to the [edgeTransport](https://github.com/pik-piam/edgeTransport) model, incl. [mrtransport](https://github.com/pik-piam/mrtransport) and [reporttransport](https://github.com/pik-piam/reporttransport) packages, will be documented in this file.
The sections in this file correspond to release versions of the [remindmodel](https://github.com/remindmodel/remind/releases).
All respective package versions for a REMIND release can be found [here](https://github.com/remindmodel/remind/tree/master/renv/archive).
The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).
edgeTransport and accompanying packages use versioning reflecting MAJOR.MINOR.PATCH notation.

## [Unreleased]
#### `edgeTransport`
#### `mrtransport`
#### `reporttransport`

### changed

- **LDV 4W class names** renamed to a size ladder: Small Car (was Subcompact Car), Lower Medium Car (was Compact Car),
  Upper Medium Car (was Midsize Car). Mini Car, Large Car, Large Car and SUV and Van are unchanged. Pure renaming without
  effect on results; reported variables change accordingly, e.g. `ES|Transport|Pass|Road|LDV|Four Wheelers|Small|Small Car`
  (`edgeTransport`, `mrtransport`, `reporttransport`)
- **LDV 4W class structure**: the body-type class Light Truck and SUV (UCD Light Truck and SUV, Multipurpose Vehicle
  and Van) is separated from the size tiers; the classes Large Car and SUV and Van are removed. The size tier Large Car
  now also carries the UCD top tier Large Car and SUV of CHA, JPN, LAM, MEA, REF and Europe and TRACCS Executive (name
  unchanged, content widened). GCAM Multipurpose Vehicle maps only to Light Truck and SUV (was counted twice). Reported
  variables change accordingly, e.g. `ES|Transport|Pass|Road|LDV|Four Wheelers|Large|Light Truck and SUV`; the reporting
  aggregates Small, Medium and Large are unchanged in content (`edgeTransport`, `mrtransport`, `reporttransport`)
- **LDV 4W class presence** per country in `mapCountrySpecificVehicleTypes.csv` regenerated from the sources: the
  classes of a country are derived from its input sources (TRACCS segments, UCD classes), mapped to the EDGE-T classes
  and checked against the GCAM 2010 demand; a class below 2.5 % of the regional LDV 4W demand is removed (rule
  documented in the help page of `mrtransport::toolLDV4WclassPresence`, checked in `calcEdgeTransportSAinputs`; the
  csv stays the declared country-specific decision tree and the reference of the input data checks). Removes artefact
  classes (Mini Car and Van in European countries without TRACCS data, Van in LAM, OAS, SSA, Upper Medium Car in OAS,
  Mini Car in REF) (`edgeTransport`, `mrtransport`)
- **Missing LDV 4W class parameters** (CAPEX, non-fuel OPEX) are filled with the values of the nearest class
  (`mrtransport::toolFillLDV4WclassGaps`) (`mrtransport`)
- **Baseline preference trends** (2020 to 2150, levels VS3 to S1S) re-anchored on the 2010 calibration with the new
  class structure: new value = new calibrated 2010 preference times the trend (file value / old calibrated 2010 value);
  for the LDV 4W classes the demand-weighted trend of the old classes forming the new class. For Light Truck and SUV
  in SSA and OAS the old file rows still described the class without the Multipurpose Vehicle demand: their 2020 value
  was below 10 % of the calibrated 2010 preference relative to the other classes of the region, so the class would have
  vanished between 2010 and 2020. These rows were set to the calibrated 2010 preference times the median file to
  calibration ratio of the region. As before, the value is constant from 2020 to 2150; the old rows of these classes
  and all other car classes of SSA carried no trend either (`edgeTransport`)

### added

- **CHANGELOG.md** [edgeTransport #414](https://github.com/pik-piam/edgeTransport/pull/414)

### removed

- **deprecated `gdxrrw` dependency** switched to read/write gdx functions based on `gamstransfer`[edgeTransport #413](https://github.com/pik-piam/edgeTransport/pull/413) [reporttransport #55](https://github.com/pik-piam/reporttransport/pull/55) [rmndt #9](https://github.com/pik-piam/rmndt/pull/9)

### fixed

### validated



## [[REMIND 3.7.0](https://github.com/remindmodel/remind/releases/tag/v3.7.0)] - 2026-07-15
#### `edgeTransport 3.18.0`
#### `mrtransport 0.16.4`
#### `reporttransport 1.4.1`

### changed

- **BET sales shares** 
  improved near-term representation [edgeTransport #405](https://github.com/pik-piam/edgeTransport/pull/405)

- **US and CAZ passenger demands** 
  added continuous growth to reflect later saturation [edgeTransport #407](https://github.com/pik-piam/edgeTransport/pull/407)

- **IND historical ES** 
  improved representation [mrtransport #55](https://github.com/pik-piam/mrtransport/pull/55) [edgeTransport #411](https://github.com/pik-piam/edgeTransport/pull/411)

- **IND truck fleet composition** improved representation of truck fleet and sizes [edgeTransport #401](https://github.com/pik-piam/edgeTransport/pull/401) [mrtransport #51](https://github.com/pik-piam/mrtransport/pull/51) [mrtransport #54](https://github.com/pik-piam/mrtransport/pull/54)


### added

- **fleet tracking 2-& 3-Wheeler**
  added technology-resolved tracking of vintages for 2W, 3W, analogous to LDVs, Busses and Trucks [edgeTransport #409](https://github.com/pik-piam/edgeTransport/pull/409) [reporttransport #50](https://github.com/pik-piam/reporttransport/pull/50)

- **iterativeEdgeTransport reloading of input data** 
  added functionality: starting from the second call in a REMIND run, unchanged edgeT input data is reloaded from the output folder [edgeTransport #408](https://github.com/pik-piam/edgeTransport/pull/408)


### removed

- **`mrcommons` dependency** was replaced by more clearly defined `mrcommonsenergy` in a larger restructuring effort in pik-piam packages [mrtransport #52](https://github.com/pik-piam/mrtransport/pull/52)


### validated

- **SSP2 NPi2025 / Mix2ICEban** 
  in-depth validation with regards to near-term realism and IEA projections
  

## [[REMIND 3.6.0](https://github.com/remindmodel/remind/releases/tag/v3.6.0)] - 2026-03-27
#### `edgeTransport 3.13.4`
#### `mrtransport 0.14.0`
#### `reporttransport 1.2.1`


## [[REMIND x.y.z](link to release tag)] - yyyy-mm-dd
#### `edgeTransport x.y.z`
#### `mrtransport x.y.z`
#### `reporttransport x.y.z`

### changed

### added

### removed

### fixed

### validated
