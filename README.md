

# HydroWIRES B1-data v1.5.0: Monthly and Weekly Hydropower Generation and Constraints for the United States

- [Overview](#overview)
- [New in version 1.5.0](#new-in-version-150)
- [Dataset columns](#dataset-columns)
- [Methodology](#methodology)
- [Steps to reproduce](#steps-to-reproduce)
- [Required input data](#required-input-data)
- [Processing pipeline](#processing-pipeline)
- [Output directory structure](#output-directory-structure)
- [R package dependencies](#r-package-dependencies)
- [Related datasets and resources](#related-datasets-and-resources)
- [License](#license)
- [Citation](#citation)

## Overview

The B1 dataset provides both monthly and weekly hydropower generation
targets and operational constraints (maximum and minimum generation,
average daily operating range) for over 1,500 hydropower plants across
the United States. The data is intended for use in energy system models
including Production Cost Models (PCMs), Capacity Expansion Models
(CEMs), and Resource Adequacy (RA) models.

The dataset is built on the [RectifHyd v1.5.0](#input-data-sources)
monthly generation estimates, which disaggregate annual EIA-923 data to
monthly resolution using observed streamflow. The B1-data pipeline
extends this by:

1.  **Adding operational constraints** – Deriving p_min, p_max, and ADOR
    parameters from 28 Pacific Northwest hydropower plants with
    high-quality hourly USACE generation data, then applying these
    parameters to all plants nationwide
2.  **Weekly disaggregation** – Breaking monthly generation targets into
    53-week resolution using daily streamflow patterns
3.  **Joining supplementary data** – HUC4 watershed flows and plant
    metadata

**Coverage:** 2001-2025, ~1,500 CONUS hydropower plants (Alaska and
Hawaii excluded)

**Download:** [Zenodo](https://doi.org/10.5281/zenodo.8212660) (all
versions)

**Code:** <https://github.com/HydroWIRES-PNNL/B1-data>

## New in version 1.5.0

- **Extended through 2025** (2001-2025) using RectifHyd v1.5.0 (EIA-923
  2025 Final), updated 2025 USGS/gauge streamflow, and updated 2001-2025
  USACE PNW hourly operational data
- **Bundled RectifHyd v1.5.0 (`RectifHyd_v1.5.0.parquet`)** directly in
  the release archive (`B1_data_1.5.0.zip`) alongside
  `B1_monthly.parquet` and `B1_weekly.parquet`, and committed
  `data/RectifHyd_v1.5.0.parquet` in the repository to simplify
  replication
- **Migrated USGS retrieval** to the modern
  `dataRetrieval::read_waterdata_daily()` OGC API (replacing legacy NWIS
  endpoints slated for retirement in Feb 2027) with retry handling for
  transient API failures
- **Includes all v1.4.1/v1.4.2 fixes**: exact within-month water-filling
  for weekly energy conservation (0.00 MWh max annual discrepancy),
  deduplicated NWD timestamps, negative flow clamping, EHA join
  consistency, deterministic `missRanger` seeds, and comprehensive
  monthly + weekly validation

See the [Changelog](#changelog) section for the full version history.

## Dataset columns

### Monthly dataset (`B1_monthly.parquet`)

- `eia_id` – EIA plant identifier
- `plant` – Plant name
- `state` – State (two-letter abbreviation)
- `ba` – Balancing authority area
- `year` – Year
- `month` – Numeric month index (1-12)
- `target_mwh` – Energy target for the month (MWh)
- `nameplate` – Maximum plant capacity (MW)
- `p_avg` – Average generation (MW) = target_mwh / n_hours
- `p_min` – Minimum generation constraint (MW)
- `p_max` – Maximum generation constraint (MW)
- `ador` – Average Daily Operating Range (MW)
- `huc4` – 4-digit Hydrologic Unit Code (zero-padded)
- `usgs_id` – USGS gauge associated with the HUC4
- `huc4_flow_cfs` – Monthly mean HUC4 streamflow (cubic feet per second)
- `datetime` – Date of the first day of the month (YYYY-MM-DD)
- `western` – Boolean: plant is in the Western US

### Weekly dataset (`B1_weekly.parquet`)

- `eia_id` – EIA plant identifier
- `huc4` – 4-digit Hydrologic Unit Code (zero-padded)
- `usgs_id` – USGS gauge associated with the HUC4
- `plant` – Plant name
- `state` – State (two-letter abbreviation)
- `year` – Year
- `jweek` – Week index (1-53)
- `week_start` – Start date of the week (YYYY-MM-DD)
- `n_hours` – Number of hours in the week (168 for weeks 1-52; 24 or 48
  for week 53)
- `target_mwh` – Energy target for the week (MWh)
- `nameplate` – Maximum plant capacity (MW)
- `p_avg` – Average generation (MW) = target_mwh / n_hours
- `p_min` – Minimum generation constraint (MW)
- `p_max` – Maximum generation constraint (MW)
- `ador` – Average Daily Operating Range (MW)
- `huc4_flow_cfs` – Weekly mean proxy streamflow (cubic feet per second)
- `datetime` – Start date of the week (YYYY-MM-DD)
- `western` – Boolean: plant is in the Western US

## Methodology

### Constraint parameter derivation

The operational constraints are derived empirically from 28 Pacific
Northwest hydropower plants operated by the US Army Corps of Engineers
(USACE). These plants have publicly available hourly generation data
(2001-2025) that allows direct computation of actual operating
parameters.

For each PNW plant, the parameters are computed from the observed hourly
power data:

    max_param = (p_max_observed - p_avg) / (nameplate - p_avg)
    min_param = p_min_observed / p_avg
    ador_param = ador_observed / (p_max_observed - p_min_observed)

These parameters are then averaged by operating mode (Run-of-River vs
Storage) and applied to all non-PNW plants:

    p_max = p_avg + max_param * (nameplate - p_avg)
    p_min = min_param * p_avg
    ador  = ador_param * (p_max - p_min)

The 28 PNW plants retain their plant-specific parameters. All other
plants use the mode-averaged parameter values.

### Weekly disaggregation

Monthly energy targets are disaggregated to weekly resolution using
daily streamflow as a proxy for daily generation patterns:

1.  For each plant, obtain daily flow data from the best available
    source:
    - **Plant-specific release/gauge data** (preferred) – from
      `2-gauge-streamflow.R`
    - **HUC4 watershed flow** (fallback) – from `1-huc4-streamflow.R`
    - **Flat allocation** (last resort) – equal daily energy when no
      flow data is available
2.  Compute daily energy allocation:
    `daily_energy = monthly_target * (daily_flow / monthly_total_flow)`
3.  Aggregate daily values into 53 fixed 7-day weeks per year (starting
    January 1, not ISO 8601 weeks)
4.  Apply weekly-based PNW parameters for weekly constraints

### PNW dam list (28 plants)

The following USACE dams in the Pacific Northwest provide hourly
generation data used for parameter derivation:

- BON – Bonneville (EIA 3075)
- CHJ – Chief Joseph (EIA 3921)
- GCL – Grand Coulee (EIA 6163)
- IHR – Ice Harbor (EIA 3925)
- JDA – John Day (EIA 3082)
- LGS – Lower Granite (EIA 3926)
- LMN – Lower Monumental (EIA 3927)
- LWG – Little Goose (EIA 6175)
- MCN – McNary (EIA 3084)
- PRD – Priest Rapids (EIA 3887)
- TDA – The Dalles (EIA 3895)
- LIB – Libby (EIA 6172)
- ALF – Albeni Falls (EIA 851)
- BCL – Big Cliff (EIA 3074)
- CGR – Cougar (EIA 3076)
- DET – Detroit (EIA 3077)
- DEX – Dexter (EIA 3078)
- DWR – Dworshak (EIA 840)
- FOS – Foster (EIA 6552)
- GPR – Green Peter (EIA 3080)
- HCR – Hills Creek (EIA 3081)
- HGH – Howard Hanson (EIA 2203)
- LOP – Lookout Point (EIA 3083)
- LOS – Lost Creek (EIA 6174)
- RIS – Roza (EIA 6200)
- RRH – Rocky Reach (EIA 3883)
- WAN – Wanapum (EIA 3888)
- WEL – Wells (EIA 3886)

## Steps to reproduce

### 1. Clone this repository

``` bash
git clone https://github.com/HydroWIRES-PNNL/B1-data.git
cd B1-data
```

### 2. Download required input data

Place the following files in the `data/` directory (see [Required input
data](#required-input-data) for full details;
`data/RectifHyd_v1.5.0.parquet` and crosswalks are already included in
this repository):

- **EHA FY2024 database**: `data/ORNL_EHAHydroPlant_PublicFY2024.xlsx`
- **HILARRI v3 database**: `data/HILARRI_v3/` (unzipped)
- **ResOpsUS time series**: `data/ResOpsUS/time_series_all/`

### 3. Install R dependencies

``` r
install.packages("renv")
renv::restore()
```

### 4. Run the processing pipeline

Execute the following scripts in order. Each script depends on outputs
from previous steps.

``` bash
Rscript 1-huc4-streamflow.R       # Download HUC4-level streamflow data
Rscript 2-gauge-streamflow.R       # Download gauge-level streamflow data
Rscript 3-hydropower.R             # Download USACE PNW dam operational data
Rscript 4-pnw-params.R             # Derive PNW constraint parameters
Rscript 5a-B1-monthly.R            # Generate monthly B1 dataset
Rscript 5b-B1-weekly.R             # Generate weekly B1 dataset
Rscript 6-validation.R             # Validate outputs and generate plots
```

All scripts can also be run from within R using
`source('script-name.R')`.

### 5. Review outputs

Final datasets will be in `output/B1_data_1.5.0/`. See [Output directory
structure](#output-directory-structure).

## Required input data

### Static datasets (downloaded once)

- **RectifHyd** (v1.5.0)
  - Monthly hydropower generation estimates for ~1,500 plants
    (2001-2025). This is the primary generation input, included directly
    in this repository as compressed Parquet and bundled inside
    `B1_data_1.5.0.zip`.
  - Location: `data/RectifHyd_v1.5.0.parquet` (included in repository)
- **EHA** (FY2024)
  - Existing Hydropower Assets database from ORNL. Provides plant
    metadata including nameplate capacity, operating mode (Run-of-River
    vs Storage), balancing authority, state, and HUC codes.
  - Location: `data/ORNL_EHAHydroPlant_PublicFY2024.xlsx`
  - Download:
    <https://doi.org/10.21951/EHA_CapacityFactor_FY2025/2570859>
- **HILARRI** (v3)
  - Hydropower Infrastructure - LAkes, Reservoirs, and Rivers database.
    Links plant IDs to dams, reservoirs, HUC codes, and GRanD IDs.
  - Location: `data/HILARRI_v3`
  - Download: <https://doi.org/10.21951/HILARRI/2474802>
- **ResOpsUS** (v2.0)
  - Observed reservoir operations (storage, inflow, outflow) for ~700 US
    reservoirs. Used for release-based flow proxies.
  - Location: `data/ResOpsUS/time_series_all/`
  - Download: <https://doi.org/10.5281/zenodo.5893641>

### Crosswalk and mapping files (included in repository)

- `data/eia_huc4.csv` – Crosswalk between EIA plant IDs and HUC4
  watershed codes
- `data/USGS_Streamgage_HUC4.csv` – Representative USGS gauge for each
  HUC4 watershed
- `data/gauge-inputs/flow_to_EIA_crosswalk.csv` – Manually curated
  mapping of EIA plant IDs to preferred streamflow gauge stations and
  data sources

### Data downloaded at runtime

The following data is downloaded automatically by pipeline scripts and
cached locally:

- **USGS NWIS** (scripts 1, 2) – Daily mean discharge from ~250 stream
  gauges (`dataRetrieval` R package). Cache: `data/usgs/`,
  `data/flow/raw/`
- **California CDEC** (script 2) – Daily reservoir release/flow for
  California dams (`cder` R package). Cache: `data/flow/raw/`
- **Reclamation RISE** (script 2) – Daily flow from Bureau of
  Reclamation facilities (RISE REST API). Cache: `data/flow/raw/`
- **Colorado CDSS** (script 2) – Daily streamflow from Colorado’s
  Decision Support Systems (CDSS REST API). Cache: `data/flow/raw/`
- **Reclamation PNH** (script 2) – Daily flow from Pacific Northwest
  Hydromet, Columbia Basin (Hydromet web service). Cache:
  `data/flow/raw/`
- **Reclamation MBH** (script 2) – Daily flow from Missouri Basin
  Hydromet (Hydromet web service). Cache: `data/flow/raw/`
- **USACE NWD** (scripts 2, 3) – Daily/hourly flow and power data from
  Army Corps Northwestern Division dams (NWD Dataquery web service).
  Cache: `data/flow/raw/`, `data/usace/`
- **ResOpsUS** (script 2) – Reservoir release time series read from
  local CSV files. Location: `data/ResOpsUS/`

## Processing pipeline

- **Step 1** – `1-huc4-streamflow.R`: Download USGS daily streamflow
  from HUC4 representative gauges. Impute missing values across gauges
  using `missRanger`.
  - Inputs: `data/eia_huc4.csv`, `data/USGS_Streamgage_HUC4.csv`
  - Output: `output/huc4_average_flows_imputed.csv`
- **Step 2** – `2-gauge-streamflow.R`: Download plant-specific flow data
  from 8 sources (USGS, CDEC, RISE, CDSS, PNH, MBH, NWD, ResOpsUS).
  Impute gaps with `missRanger`.
  - Inputs: `data/gauge-inputs/flow_to_EIA_crosswalk.csv`
  - Outputs: `data/flow/proc/flow_all_td.csv`,
    `data/flow/proc/flow_all_sp.csv`
- **Step 3** – `3-hydropower.R`: Download USACE hourly dam data (power,
  forebay, inflow, outflow) for 28 PNW dams from NWD web services.
  Aggregate to daily.
  - Inputs: NWD web services (28 dams)
  - Outputs: `output/pnw_hourly_power.csv`, `output/pnw_daily_data.csv`
- **Step 4** – `4-pnw-params.R`: Analyze PNW hourly power data to derive
  max/min/ADOR constraint parameters by mode (monthly and weekly).
  - Inputs: `output/pnw_hourly_power.csv`, EHA database
  - Outputs: `output/PNW_28_max_min_ador_parameters.csv`,
    `output/PNW_28_max_min_ador_parameters_WEEKLY_BASED.csv`
- **Step 5a** – `5a-B1-monthly.R`: Combine RectifHyd monthly generation
  with EHA metadata and PNW-derived constraints. Join HUC4 flows.
  - Inputs: `data/RectifHyd_v1.5.0.parquet`, EHA, PNW params, HUC4 flows
  - Output: `output/B1_data_1.5.0/B1_monthly.parquet` (and bundled
    `RectifHyd_v1.5.0.parquet`)
- **Step 5b** – `5b-B1-weekly.R`: Disaggregate monthly targets to weekly
  using daily flow patterns. Apply weekly constraint parameters.
  - Inputs: Monthly B1, gauge flows, HUC4 flows, weekly PNW params
  - Output: `output/B1_data_1.5.0/B1_weekly.parquet`
- **Step 6** – `6-validation.R`: Validate outputs through integrity
  checks, comparisons with RectifHyd source and previous B1 versions.
  - Inputs: B1 monthly/weekly, RectifHyd, previous versions
  - Outputs: `output/validation_report.txt`, `output/validation_plots/`

## Output directory structure

    output/
    ├── huc4_average_flows_imputed.csv               # HUC4 daily streamflow (from step 1)
    ├── pnw_hourly_power.csv                         # PNW hourly power data (from step 3)
    ├── pnw_daily_data.csv                           # PNW daily dam data (from step 3)
    ├── PNW_28_max_min_ador_parameters.csv           # Monthly PNW parameters (from step 4)
    ├── PNW_28_max_min_ador_parameters_WEEKLY_BASED.csv  # Weekly PNW parameters (from step 4)
    ├── B1_data_1.5.0/
    │   ├── B1_monthly.parquet                           # Final monthly dataset
    │   ├── B1_weekly.parquet                            # Final weekly dataset
    │   └── RectifHyd_v1.5.0.parquet                     # Source RectifHyd monthly dataset
    ├── validation_report.txt                        # Validation summary
    └── validation_plots/                            # Diagnostic plots
        ├── 01_generation_timeseries.png
        ├── 02_seasonal_pattern.png
        ├── 03_b1_vs_rectifhyd.png
        ├── 04_constraints_by_size.png
        ├── 05_weekly_vs_monthly.png
        ├── 06_capacity_factor_distribution.png
        ├── 07_version_comparison_aggregate.png
        └── version_comparisons/
            ├── B1_version_compare_monthly_all_plants.pdf
            └── B1_version_compare_weekly_all_plants.pdf

## R package dependencies

R dependencies are managed with `renv`. After cloning, run
`renv::restore()` to install all packages at their locked versions. Key
packages include:

- `tidyverse` – Data manipulation and visualization
- `arrow` – Reading/writing Parquet files
- `readxl` – Reading EIA and EHA Excel spreadsheets
- `dataRetrieval` – USGS NWIS streamflow data retrieval
- `cder` – California CDEC data retrieval
- `missRanger` – Random forest imputation for missing streamflow values
- `janitor` – Column name cleaning
- `glue` – String interpolation
- `paletteer` – Color palettes for diagnostic plots
- `conflicted` – Explicit function conflict resolution
- `renv` – Reproducible R package management

### GridView conversion (Python)

The `gridview-inputs/` directory contains Python scripts to convert B1
datasets into GridView PCM input format:

- `monthly_GV_Format.py` – Converts monthly B1 data
- `weekly_GV_Format.py` – Converts weekly B1 data
- Uses crosswalk file: `gridview_to_EIA_ID_v2.csv`

## Related datasets and resources

### Input data sources

- [RectifHyd v1.4.0](https://data.pnl.gov/group/478/nodes/dataset/38450)
  – Monthly hydropower generation estimates for ~1,500 plants
  (2001-2024). The primary generation input to B1-data.
- [EIA-923](https://www.eia.gov/electricity/data/eia923/) – US Energy
  Information Administration monthly and annual power generation data
  from Form 923 (and earlier Form 906/920). RectifHyd disaggregates the
  annual values from this dataset.
- [ORNL Existing Hydropower Assets
  (EHA)](https://doi.org/10.21951/EHA_CapacityFactor_FY2025/2570859) –
  Database of ~2,300 US hydropower plants with nameplate capacity,
  operating mode (Run-of-River vs Storage), balancing authority, state,
  and HUC codes.
- [HILARRI](https://doi.org/10.21951/HILARRI/2474802) – Hydropower
  Infrastructure - LAkes, Reservoirs, and Rivers database linking
  hydropower plants to dams, reservoirs, river reaches. Provides GRanD
  IDs, NHDPlus COMIDs, and HUC codes. v1.1 used for B1-data-1.4; v3 used
  for RectifHyd-1.4.
- [ResOpsUS](https://doi.org/10.5281/zenodo.5367383) – Observed
  reservoir operations (storage, inflow, outflow) for ~700 major US
  reservoirs (Steyaert et al. 2022). Time series largely cover
  1930-2020.

### Streamflow data sources accessed at runtime

- [USGS NWIS](https://waterdata.usgs.gov/nwis) – Daily and instantaneous
  streamflow at thousands of gauges nationwide. Accessed via the
  `dataRetrieval` R package.
- [California CDEC](https://cdec.water.ca.gov/) – California Data
  Exchange Center providing reservoir and streamflow data. Accessed via
  the `cder` R package.
- [Reclamation RISE](https://data.usbr.gov/rise/api) – Bureau of
  Reclamation’s Information Sharing Environment. Provides daily
  flow/release data at Reclamation facilities.
- [Colorado CDSS](https://dwr.state.co.us/tools/statetype) – Colorado’s
  Decision Support Systems providing streamflow and diversion data.
- [Reclamation Pacific Northwest
  Hydromet](https://www.usbr.gov/pn/hydromet/) – Daily hydromet data for
  Columbia Basin facilities (Reclamation’s Pacific Northwest Region).
- [Reclamation Missouri Basin
  Hydromet](https://www.usbr.gov/gp/hydromet/) – Daily hydromet data for
  Missouri Basin facilities (Reclamation’s Great Plains Region).
- [USACE NWD
  Dataquery](https://www.nwd-wc.usace.army.mil/dd/common/dataquery/www/)
  – Army Corps of Engineers Northwestern Division near-real-time and
  historical data for Columbia Basin dams. Provides hourly power,
  forebay, inflow, and outflow data for 28 PNW dams.

### Alternative and complementary hydropower datasets

- [RectifHydPlus
  v1.1](https://hydrosource.ornl.gov/data/datasets/rectifhydplus_v1-1/)
  – Alternative monthly hydropower generation dataset from ORNL covering
  ~593 plants (\>10 MW) from 1980-2019. Uses additional data sources
  including DayFlow simulated streamflow, ISTARF reservoir simulation,
  and direct EIA spreadsheet reading. See [Turner
  2025](https://www.nature.com/articles/s41597-025-05323-y).
- [HESC v2](https://hydrosource.ornl.gov/) – Hydropower Energy Storage
  Capacity dataset from ORNL, providing energy storage estimates for US
  hydropower reservoirs.
- [PUDL](https://catalyst.coop/pudl/) – Public Utility Data Liberation
  project, providing cleaned and standardized EIA data as Parquet files.
  Used in B1-data v2.0.

### Other versions of B1-data

- [B1-data v1.4.2](https://zenodo.org/records/25509379)
- [B1-data v1.4.1](https://zenodo.org/records/25488072)
- [B1-data v1.3](https://zenodo.org/records/13351949)
- [B1-data v1.2](https://zenodo.org/records/10574003)
- [B1-data v1.1](https://zenodo.org/records/8408246)

### Tools and software

- [Grid Hydro](https://data.pnl.gov/group/478/nodes/project/37909) –
  PNNL’s home for hydrology and hydropower related resources.
- [hydrofixr](https://github.com/pnnl/hydrofixr) – R package for
  retrieving and processing USACE hydropower dam data. Used in B1-data
  v1.3 and earlier; replaced by direct NWD API calls in v1.4.

### Key publications

- Steyaert, J.C., Condon, L.E., Turner, S.W.D. & Voisin, N. (2022).
  ResOpsUS, a dataset of historical reservoir operations in the
  contiguous United States. *Scientific Data* 9, 34.
  <https://doi.org/10.1038/s41597-022-01134-7>
- Turner, S.W.D., Voisin, N. & Nelson, K. (2022). Revised monthly energy
  generation estimates for 1,500 hydroelectric power plants in the
  United States. *Scientific Data* 9, 675.
  <https://doi.org/10.1038/s41597-022-01748-x>
- Bracken, C., Son, Y., Broman, D. et al. GODEEEP-hydro: Historical and
  projected power system ready hydropower data for the United States.
  Sci Data 12, 875 (2025). <https://doi.org/10.1038/s41597-025-05097-3>
- Turner, S.W.D. (2025). Monthly generation for 593 hydropower plants in
  the United States: 1980-2022. *Scientific Data*.
  <https://www.nature.com/articles/s41597-025-05323-y> – **RectifHydPlus
  paper.**

## Changelog

**Version 1.5.0** (Dec 2026)

- Extended dataset through 2025 (2001-2025) using RectifHyd v1.5.0
  (EIA-923 2025 Final) and 2025 streamflow/USACE data
- Bundled source `RectifHyd_v1.5.0.parquet` inside `B1_data_1.5.0.zip`
  and in the repository (`data/RectifHyd_v1.5.0.parquet`)
- Migrated USGS retrieval to `dataRetrieval::read_waterdata_daily()` OGC
  API with retry handling

**Version 1.4.2** (Dec 2026)

- Bundled source `RectifHyd_v1.4.1.parquet` inside `B1_data_1.4.2.zip`
  and in the repository (`data/RectifHyd_v1.4.1.parquet`) for
  self-contained distribution and easier replication; B1 monthly and
  weekly outputs are identical to v1.4.1 (2001-2024)

**Version 1.4.1** (Dec 2026)

- Bug fix release for 2001-2024 built on RectifHyd v1.4.1
- Fixed NWD duplicate daily timestamps causing inflated weekly `n_hours`
  for 29 PNW dams
- Clamped negative daily flows to 0, fixing weekly energy conservation
  and `NA` targets
- Fixed EHA join (eliminating `NA` constraints for 11 plants),
  historical median fill, and `target_mwh == p_avg * n_hours`
  consistency
- Fixed weekly release-flow fallback logic, leap-year check, and
  expanded `6-validation.R`

**Version 1.4.0** (Jan 2026)

- Updated data through 2024
- Removed hydrofixr dependency; USACE data downloaded directly from NWD
  web services
- Annual files combined into single monthly and weekly output files
- Code refactored for better maintainability
- New validation script with diagnostic plots
- Fixed a bug with HUC4 proxy flow affecting ~130 small plants

**Version 1.3.0** (Aug 2024)

- Uses RectifHyd 1.3 which includes several hundred new observed flow
  data locations from a variety of sources (USGS, CDEC, RISE, CDSS, PNH,
  MBH, NWD, ResOpsUS)

**Version 1.2.0** (Dec 2023)

- Adds hydro plant data (forebay, inflow, outflow) for Pacific Northwest
  plants and HUC4 flow data for most plants

**Version 1.1.2** (Nov 2023)

- Updates the data using final EIA 2022 data

**Version 1.1.0** (Aug 2023)

- Extends the data to 2022 using updated versions of the underlying data

## License

BSD 2-Clause License.

Copyright (c) 2024, Pacific Northwest National Laboratory. All rights
reserved.

## Citation

If you use this dataset, please cite:

> Bracken, C., Broman, D. & Voisin, N. (2026). HydroWIRES B1-data:
> Monthly and Weekly Hydropower Generation and Constraint Data (Version
> 1.5.0) \[Data set\]. Zenodo. <https://doi.org/10.5281/zenodo.8212660>

## Authors

Cameron Bracken (PNNL), Daniel Broman (PNNL), Nathalie Voisin (PNNL)

## Corresponding authors

cameron.bracken@pnnl.gov, nathalie.voisin@pnnl.gov
