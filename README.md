# Sagebrush Conservation Design Version 2 (SCDv2): Modeling Sagebrush Ecological Integrity in the Western United States from 2020 to 2025

## Authors: 
Geoffrey Bedrosian, geoffrey_bedrosian@fws.gov, US Fish and Wildlife Service, Denver, CO 80225, USA. Corresponding author.

Alexander V. Kumar, alexander_kumar@fws.gov, US Fish and Wildlife Service, Fort Collins, CO 80526, USA

David M. Theobald, dmt@davidmtheobald.com, Conservation Planning Technologies, Fort Collins, CO, 80521, USA

Matthew Rigge, mrigge@usgs.gov,  U.S. Geological Survey, Earth Resources Observation and Science Center, Sioux Falls, SD 57198, USA.

Sarah McCord, sarah.mccord@usda.gov, USDA ARS Jornada Experimental Range, Las Cruces, NM 88003

Martin C. Holdrege, mholdrege@usgs.gov, U.S. Geological Survey, Northwest Climate Adaptation Science Center, Seattle, Washington 98195, USA and Oak Ridge Institute for Science and Education, Oak Ridge, Tennessee 37830, USA.

## Abstract:

Sagebrush ecosystems across the western United States face ongoing degradation from invasive annual grasses, conifer encroachment, and severe wildfires. The Sagebrush Conservation Design (SCD) provides a spatially explicit framework quantifying ecological condition by classifying landscapes into Core Sagebrush Areas, Growth Opportunity Areas, and Other Rangeland Areas. Here, we present the SCD version 2 (SCDv2), extending spatial predictions of ecological conditions from 2020 through 2025 at a 90 m spatial resolution. SCDv2 integrates updated vegetation cover products—Rangeland Analysis Platform Sentinel-2 (RAP 10-m) and Rangeland Condition Monitoring Assessment and Projection version 8 (RCMAPv8)—with updated human modification data. We evaluated multiple model configurations against independent field measurements from rangeland monitoring programs. A geometric mean ensemble of RAP 10-m and RCMAPv8 provided the highest overall accuracy and lowest bias for vegetation functional groups when validated against field data. SCDv2 spatial products offer increased accuracy and additional temporal coverage to inform conservation planning, resource prioritization, treatment evaluation, and strategic land management.

##Code
code/AIM Withheld Data  - Google Earth Engine JavaScript

RAP_RCMAP_AIM_20260706.R - Joining AIM Field Data to Model Values

code/RAP_RCMAP_AIM_20260706.R - Validation statistics

code/Level III Ecoregion Bias Analysis - Google Earth Engine JavaScript

code/EcoLevel3_bias_20260707.R - Eco level 3 - Accuracy and Bias Statistics

code/Q-Change SCDv1 2020 to SCDv2 2020 - Google Earth Engine JavaScript

code/SCD Model Agreement - Google Earth Engine JavaScript

## Spatial Data at https://zenodo.org/records/22102675
SEI_v3f_2022_2025_90_20260701_Q5sc3.tif - The Sagebrush Conservation Design version 2 with classes of sagebrush ecological integrity for the sagebrush biome of the western United States during 2022–2025. Classes are 1 = Core Sagebrush Areas, 2 = Growth Opportunity Areas, 3 = Other Rangelands Areas, and 0 = Non-rangelands Mask (i.e., No Data). ESPG: 4326.

SEI_v3f_2022_2025_90_20260701_Q5sc3.tif.lyrx - ArcGIS Pro layer file.

SEI_v3f_2022_2025_90_20260701_Q5sc3_Albers.tif - The Sagebrush Conservation Design version 2 with classes of sagebrush ecological integrity for the sagebrush biome of the western United States during 2022–2025. Classes are 1 = Core Sagebrush Areas, 2 = Growth Opportunity Areas, 3 = Other Rangelands Areas, and 0 = Non-rangelands Mask (i.e., No Data). ESPG: 5070.

<img width="3000" height="3000" alt="SCD2025_20260727" src="https://github.com/user-attachments/assets/2cc6e0b0-29a5-4653-9206-b5d884f17829" />

