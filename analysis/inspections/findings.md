# Vehicle inspections and net survival: rule tables and a county comparison

Started 2026-12-11 from the user's suggestion that safety and emissions inspections may push vehicles to retire or leave a state, and that their absence may draw vehicles in. Two pieces are done: rule tables for 2014 to 2025, and a comparison of emissions-testing counties with the rest of the same state. Nothing here has been applied to the paper or the models.

**Labels.** *Shown* means the data establish it. *Consistent with* means the data fit an explanation that was not verified. Rates are annual net survival (registrations at year-end y+1 over year-end y for the same model years), all owners and light-duty classes. "Net" includes moves between counties and states, lapsed registrations and scrappage; the data cannot tell these apart.

## Files

| File | What it is |
|---|---|
| `state_safety_inspection_rules.csv` | Safety inspection rule per state, with dated changes, exemptions, source and quote |
| `state_year_safety_inspection.csv` | Share of each calendar year 2014 to 2025 in which safety inspection was required, and frequency |
| `county_emissions_testing.csv` | Every county with emissions testing at any time in 2014 to 2025, with coverage, start and end dates, source |
| `state_emissions_rules.csv` | Emissions rule per state: scope, frequency, model-year parity, exemptions, dated changes, source and quote |
| `emissions_tested_ages.csv` | The tested ages as coded for the comparison (my reading of the rules above) |
| `00_build_state_year_safety.R`, `00_build_emissions_tables.R` | Build the derived tables |
| `01_emissions_county_comparison.R` (+ `.log`) | The county comparison; writes the `emissions_county_*.csv` result tables |
| `lookup_raw/` | The lookup results as returned, before combining |
| `docs/figures/inspections/emissions_county_diff_by_age.png` | Difference by age for the 23 states |

The CSV files fall under the repo's ignore rule for `analysis/` data, so only the scripts and this note are trackable.

## How the rules were found

Three research passes on 2026-12-11 (web search, then the state page, statute or regulation opened and quoted). Four emissions rows were checked a second time against the page: Texas and Ohio matched; Georgia matched on the 2026 page (model years 2002 to 2023 tested, 13 counties); Virginia's statute reads "less than 25 calendar years", so the last tested age was set to 24, not 25.

Not confirmed, and marked in the tables:
- Safety: the 34 "none" rows rest on the GAO report (GAO-15-705) and Wikipedia, not on state pages. Old-vehicle exemptions for Delaware, Louisiana, Mississippi, Utah and West Virginia.
- Emissions: California's 18 change-of-ownership-only counties are the remainder after the two DMV lists. Missouri's new-vehicle exemption (statute says four years, programme site says two). Louisiana's new-vehicle exemption. The dates for North Carolina's 2022 change and Tennessee's January 2022 end come from search results. Washington zip codes were assigned to counties by inference.
- `coverage_class` values "most" and "minor" are my judgement of where a part-covered county's vehicles are; the sources do not give this.

## Safety inspection, 2014 to 2025

Seventeen states required periodic safety inspection of passenger vehicles at some point in the window: Delaware, Hawaii, Louisiana, Maine, Massachusetts, Mississippi, Missouri, New Hampshire, New York, North Carolina, Pennsylvania, Rhode Island, Texas, Utah, Vermont, Virginia and West Virginia.

- Ended: Mississippi 2015-07-01, Utah 2018-01-01, Texas 2025-01-01.
- Changed: West Virginia annual to biennial 2024-01-01; Missouri new-vehicle exemption 5 to 10 model years 2019-08-28; North Carolina old-vehicle exemption 35 to 30 years 2019-10-18; Delaware new-vehicle waiver 5 to 7 model years 2017-09-21.
- After the window: New Hampshire (repeal effective 2026-01-31) and Louisiana (2027-01-01).

Safety rules are statewide, so there is no within-state comparison. A first look across states (not controlled for region, salt or income): pooled annual net survival in the 16 states with inspection in July 2015 is below the other 35 jurisdictions by 1.0 points at ages 2 to 8, 1.8 at ages 9 to 15, 2.5 at ages 16 to 22 and 2.6 at ages 23 to 30. The inspection states are mostly in the Northeast, so this is not evidence of an effect on its own.

*Related paper (found 2026-12-11 at the user's request; abstracts only, full text not read).* Forsythe, Jha, Michalek and Whitefoot use the staggered removal of state safety inspection programmes as an instrument for fleet size. The first stage is the result closest to this work: removing safety inspections raised fleet size by 3 to 4% on average in the 2022 working paper, and by 5% in the abstract of the 2026 journal version as reported by a search summary (I did not read the journal abstract myself). Their main result is that the fleet-size elasticities of travel and gasoline use are below one. Not yet known from the abstracts: which removals and years they use, the registration data and its level (state or county), any split by vehicle age, and whether they separate scrappage from moves between states. Those are the points to check before comparing with the repeal checks listed under "Not done".

## Emissions testing: counties against the rest of the same state

**Method.** For each of the 23 states where testing covers only some counties, counties were grouped as testing or rest for each year-pair (a county whose programme started or ended during a pair is left out of that pair). Rates were pooled over the pairs with testing in force. Tests falling in a pair are those of calendar year y+1, so rules are coded on test-year age A = Age1 + 1. State-years on the coverage-break list are left out.

**Shown.**

1. *Testing counties sit below the rest of their state at almost every age*, by about 1 to 5 points a year at ages 5 to 23. This level is not evidence of a testing effect: the testing counties are the urban ones, and the gap is as large or larger at ages too new to be tested.

2. *In the five states with a rolling exemption at about 25 years, the gap closes at exactly that age.* Difference in points, testing minus rest:

   | State | Ages 19–23 (tested) | Age 24 (first exempt year) | Ages 26–30 (exempt) |
   |---|---|---|---|
   | Georgia | −4.0 | +4.0 | +0.4 |
   | Ohio | −3.4 | +4.6 | +1.5 |
   | Texas | −2.7 | −0.8 | 0.0 |
   | Virginia | −3.8 | −1.3 | 0.0 |
   | Washington (to 2019) | −3.7 | +0.9 | −0.7 |

   In states with no exemption near that age (Arizona, California, Colorado, Nevada, Oregon, Utah, Tennessee, New Mexico) the gap runs smoothly through ages 23 to 26.

3. *The change is in the testing counties, not the rest of the state.* Georgia: the testing counties' rate goes from 86.6% at age 23 to 93.3% at age 24 and settles near 90.4%; the rest of the state stays between 89.2% and 89.5% across those ages.

4. *The step disappears when testing ends.* Washington's former testing counties in 2020/21 to 2024/25 show a flat gap of −1.6 to −2.2 points from age 20 to age 30, with no change at 24.

5. *Where the exemption is a fixed model year (1995 and older in Illinois, Maryland, Missouri and Wisconsin), the step is small*: 0.3 to 1.5 points, against 2.2 to 5.5 points in the rolling-exemption states.

6. *Before and after a programme ended, ages 10 to 23* (testing or former testing counties minus rest):

   | State | Testing in force | After it ended |
   |---|---|---|
   | Tennessee | −4.2 | +0.4 |
   | Idaho | −1.7 | 0.0 |
   | Washington | −3.6 | −2.1 |

   The same gap narrowed by about 0.8 points (median; range −0.8 to +3.5) between 2014/15–2019/20 and 2022/23–2024/25 in the 20 states that kept testing. Tennessee's change of 4.6 points is outside that range; Idaho's and Washington's are inside it.

**Consistent with, not verified.**
- Testing lowers the number of registered vehicles in testing counties at tested ages. The size away from age 25 is not pinned down: the rolling-exemption states suggest 2 to 5 points a year just below the threshold, the fixed-model-year states suggest under 1.5.
- Part of the effect is registration, not scrappage. The first exempt year runs above the rest of the state in Georgia and Ohio, which fits vehicles coming back onto the register once exempt. The rest of the state does not dip at that age, so they are not mainly coming from other counties of the same state.
- The two-year sawtooth in Indiana, Ohio and Washington is the model-year-parity test schedule, as already found for Indiana and Illinois.

## Not done

- Rule-change checks for the safety repeals (Mississippi 2015, Utah 2018, Texas 2025) and for the counties North Carolina dropped in 2018 and 2022.
- The entry side: whether states or counties without inspections gain older vehicles.
- A metro-against-non-metro control in states with no programme, to size the urban gap by age.
- Statewide emissions programmes (Connecticut, Delaware, DC, Massachusetts, New Hampshire, New Jersey, New York, Rhode Island, Vermont) have no within-state comparison.
- Owner type, vehicle class and powertrain splits.
- The 25-year threshold is also the antique-plate age in several of these states. Antique plates apply statewide, so they should cancel in the difference, but uptake by county was not checked.

## Sources

- GAO-15-705, Vehicle Safety Inspections (August 2015): https://www.gao.gov/assets/gao-15-705.pdf
- Forsythe, Connor R., Akshaya Jha, Jeremy J. Michalek, and Kate S. Whitefoot. 2026. "Externalities of Policy-Induced Scrappage: The Case of Automotive Safety Inspections." *Journal of the Association of Environmental and Resource Economists* 13 (2): 355–387. https://doi.org/10.1086/739286. (Citation checked against the Crossref record, 2026-12-11.) Working paper version: NBER Working Paper 30546, October 2022, "Externalities of Policy-Induced Scrappage: The Case of Automotive Regulations", https://doi.org/10.3386/w30546.
- One or two source links per row in the four rule tables.
