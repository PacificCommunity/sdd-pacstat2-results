# sdd-pacstat2-results
Code for monitoring the project development objective indicator and some of the intermediat indicators of the Innovation and Capacity Building for Pacific Statistics, Phase 2 project (PacStat2), funded by the World Bank and implemented by SPC, Kiribati, Tonga and Tuvalu.

For example, by monitoring the completeness and currency by country of official statistics such as estimates of population, SDG indicators, etc

## Results framework for PacStat 2

The following table summarising the results framework for PacStat2 should exactly match what is in the Project Paper (PP) and the Project Operational Manual (POM). In the event of disagreement the PP is definitive and others should be edited to match that.

* *PDO* = Project Development Objective. The overall objectives of the project as a whole, do not necessarily relate to a particular component or activity but should be the net result of all the activities.
* *IR* = Intermediate Result. IR1.x relates to component 1 (which focuses on the participating countries i.e. Tuvalu, Tonga and Kiribati). IR2.x relates to component 2, which is regionally focused work. However, IR 1.5 has been misnumbered by mistake; the target actually refers to all IDA countries (i.e. regional) and it should be part of component 2. See the POM for more details.

| Results Level | Indicator | Baseline | End Target | Reporting Frequency |
|---|---|---:|---:|---|
| PDO 1 | Share of core statistics in the regional dissemination platform that are present, current, and meet minimum quality standards for Pacific IDA countries. | 27% | 37% | Semi-Annual |
| PDO 2 | Number of core statistics, in the three participating countries where the cost of producing and publishing the indicator has decreased 10% in constant local currency. | 0 | 6 | Semi-Annual |
| PDO 3 | Number of unique statistical measures with regionally agreed definitions and metadata, formally endorsed by PSMB and published on a regional platform for at least three countries | 8 | 100 | Semi-Annual |
| IR 1.1 | Number of major statistical data collections applying project-supported innovations | 0 | 6 | Quarterly |
| IR 1.2 | Number of core statistics produced in the participating countries that are newly using an administrative data source because of the project | 0 | 6 | Semi Annual |
| IR 1.3 | Number of core dissemination products produced using regional standard methods and templates with the support of the project in the participating countries | 0 | 15 | Quarterly |
| IR 1.4 | Percentage of surveyed users agreeing that project-supported statistical products or dissemination activities were useful | 0 | 70 | Semi-Annual |
| IR 1.5 | Number of countries with at least half of the quantitative UNSD Minimum Set of Gender Indicators (n=24) sourced within the last 10 years and published on the regional dissemination platform. | 2 | 7 | Semi-Annual |
| IR 2.1 | Number of PSMB meetings taking substantive decisions (e.g. approval or giving direction) and attended by at least three Pacific IDA countries | 0 | 10 | Quarterly |
| IR 2.2 | Number of unique passing grades¹ in post-training assessments of National Statistical System staff in Pacific IDA countries attending project trainings and workshops | 0 | 100 | Quarterly |
| IR 2.3 | Number of unique passing grades in post-training assessments of SPC staff attending project trainings and workshops | 0 | 50 | Quarterly |
| IR 2.4 | Number of substantial statistical-related products, in IDA countries, other than those counted in component 1, developed with support of the project | 0 | 15 | Semi-Annual |

The following indicators particularly lend themselves to automated reporting, the code for which should be in this repository:
* PDO 1
* IR 1.5

The script regular-use/pacstat2/00-pacstat2-build.R should run cleanly and be execute every few months. As well as give us the latest value of the headline indicators, it saves a snapshot of the number and currency of indicators in PDH.Stat.
