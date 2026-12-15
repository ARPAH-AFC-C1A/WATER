# **Understanding Water Contaminant Data**

*A primer for the water service site area-level enhancement data sets: Where water service data come from, how its tables work, how to link them to further information, and what the known caveats are.*

# 1. Purpose of this document

This is a working reference for anyone pulling or reviewing area-level water service data. It's meant to sit alongside the variable summary workbook and answer the "why this table, why this caveat" questions before they come up individually. It's not a replacement for the WATER EPI Lab documentation linked in Section 5.

“Water_Service_Areas.R” contains code for cleaning the raw data files.

# 2. Drinking Water Systems in the U.S.

The EPA classifies Public Water Systems (PWS) into three types:

- **Community Water Systems (CWS)**: systems that serve the same population year-round.

- **Non-Community Water Systems**: systems that service workplaces, schools, parks, etc. These can be further broken down into:

  - **Non-Transient Non-Community Water Systems**: systems that serve at least 25 of the same people for at least six months of the year (e.g. schools).

  - **Transient Non-Community Water Systems**: systems that provide water to a place where people do not stay for long periods (e.g. campgrounds).

CWS boundaries sometimes align with other geographies, such as counties, but often follow their own distinct spatial forms. There are approximately 45,000 community water systems and 80,000 non-community water systems. Together, these public water systems provide drinking water to approximately 85% of people in the US (US EPA 2024). More information on Public Water Systems can be found <https://www.epa.gov/dwreginfo/information-about-public-water-systems>.

# 2. The EPA’s Databases

The Safe Drinking Water Act (1996) required that every six years, the EPA conduct a review of drinking water regulations so that necessary regulatory revisions could be made.

The Six Year Review contains analysis of occurrence and exposure to potential toxins in water service systems. We draw from recent reviews (Review 2, 2000-2005, Review 3, 2006-2011, and Review 4, 2012-2019). For each of these reviews, the Contaminant Occurrence Database covers between 132,000-140,000 public water systems across the US, serving between 254-301 million people (USEPA 2010, 2016, 2024) or roughly 95% of all public water users (Rajeev et al. 2026). Further information on Six Year Reviews can be found here: <https://www.epa.gov/dwsixyearreview>

# 3. Water Service Area Boundaries

Water service area boundaries are gathered from the EPA’s Office of Research and Development. Of the more than 45,000 CWS in existence, the EPA maps 44,415 (93.4%, serving 99.4% of the CWS population) to boundaries. However, the boundaries are not uniformly documented: about half (18,374) of the boundaries are gathered through state documentation systems, and the other half (24,369) are modelled using a combination of a decision tree and a random forest algorithm. The EPA notes that “When detailed (accurately drawn and not simplified polygons such as county or city boundaries) public water service area boundaries are publicly available from state or municipal sources, we consider those to be authoritative and use them instead of modeled boundaries.” Therefore, it is possible that the boundaries are incorrect.

# 4. WATER EPI Lab Drinking Water Repository

The WATER EPI repository uses data from the EPA Six Year Reviews when available (which represents over 95% of all public water systems). In cases where data is not available (or when more complete data is available from states), WATER EPI has scraped data from state records.

Water systems report levels of detection (LODs) for each contaminant, and when reported values are lower than the LOD, the WATER EPI repository replaces them with the LOD/√2. If the LOD is not available, the EPA’s minimum reporting level (MRL) or modal method detection limit (MDL) is used instead. Because MRLs, MDLs, and LODs vary, the repository created “imputed” variables for Arsenic to standardize reporting across time. We use the imputed values for Arsenic measurements prior to 2006.

The data include CWS estimates for contaminants, which are treated as time-invariant. At the tract level, water contaminants are estimated for 2000, 2010, and 2020. At the ZCTA level, contaminants are estimated for 2010 and 2020.

| Geography              | Years                      | Method      |
|------------------------|----------------------------|-------------|
| Community Water System | Time-invariant (2000-2026) | Standard    |
| Tract                  | 2000, 2010, 2020           | Standard    |
| ZCTA                   | 2010                       | Alternative |
| ZCTA                   | 2010, 2020                 | Standard    |
| County                 | 2010, 2020                 | Standard    |

The WATER EPI repository notes that “Study teams are encouraged to closely evaluate the SMF for each contaminant they are interested in evaluating to identify the most appropriate averaging period for their particular study.” While some contaminant levels are available on smaller time scales, the repository **strongly** recommends estimating contaminants at the following time scales, in alignment with the EPA’s Standardized Monitoring Frameworks (SMFs):

| Contaminant                                                    | Recommended Estimates  | Framework              |
|----------------------------------------------------------------|------------------------|------------------------|
| Most inorganics, including arsenic, barium, chromium, selenium | Three year average     | SMF                    |
| Uranium                                                        | Eight year average     | SMF                    |
| Summed nitrate/nitrite                                         | Yearly average         | SMF/Radionuclides Rule |
| Lead and copper                                                | Yearly max and average | Lead and Copper Rule   |
| Disinfection byproducts                                        | Quarterly              | SMF                    |

# 5. Caveats

The EPA’s minimum reporting level for arsenic changed from the Second Review onwards, from 1 μg/L to 5 μg/L, which means that many of the imputed values decrease over time. In the “imputed” variables, the values are modified to assume that imputed values carry forward in the years in between reviews (check).

In some cases, the data contain more specific estimates, but using the timescales referred to above is recommended (for instance, the data contain yearly estimates for arsenic, but the repository recommends using three year averages).

Some contaminants should be carried forward/backward to impute missing values, but disinfection byproduct contaminants should not (because they vary seasonally and quarterly).

Lead and copper data are sourced differently than the rest of the contaminants, and the WATER EPI repository notes that “significant concerns and uncertainties remain regarding the utility and best interpretation of these estimates given the unique source profiles for lead and copper and the significant variability within drinking water systems, within buildings, and even across seasons.”

Known issues with the water service boundaries include overlapping boundaries, incorrect locations, and missing systems.

# 6. Documentation 

Water EPI Lab Drinking Water Repository: [Zenodo Repository](Zenodo%20Repository) , [QC R Code](https://www.dropbox.com/scl/fi/zc3totg9kd2vt7se3y1kr/qc_ex_code_19June2025.R?rlkey=psbm6dfphdieqsclzhgx4imtx&dl=0)

Community Water Service System: [Technical Documentation](https://epa.maps.arcgis.com/home/item.html?id=609326a2d1024f2da42ac53f68f40db6#overview), [GitHub](https://github.com/USEPA/ORD_Water_Source_2020)

**References**

Rajeev, Tushara, Yutong Chen, Tessa Bloomquist, and Anne Nigra. 2026. “WATER EPI Lab Drinking Water Repository.” doi:10.5281/zenodo.20443826.

US EPA, OW. 2024. “Public Water System Service Areas.” https://www.epa.gov/ground-water-and-drinking-water/public-water-system-service-areas.

USEPA. 2010. *Analysis of Regulated Contaminant Occurrence Data from Public Water Systems in Support of the Second Six-Year Review of National Primary Drinking Water Regulations*.

USEPA. 2016. *Analysis of Occurrence Data from the Third Six-Year Review of Existing National Primary Drinking Water Regulations: Chemical Phase Rules and Radionuclides Rules*.

USEPA. 2024. *Analysis of Regulated Contaminant Occurrence Data from Public Water Systems in Support of the Fourth Six-Year Review of National Primary Drinking Water Regulations: Chemical Phase and Radionuclides Rules*.
