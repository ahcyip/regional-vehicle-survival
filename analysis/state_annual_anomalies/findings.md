# Anomalies in the state grid of annual net survival rates

Review of `docs/figures/paper_trb/fig2b_states_annual_by_yearpair.png`, run 2026-12-09 (scheduled task). All rates are all light-duty classes and owner types summed, CY2/CY1 at `Age1`, as in the figure. "Points" are percentage points of the annual rate. "Vehicles" are CY1 × the deviation, per year-pair unless stated. Rounded aggregate counts only.

**Inputs and checks.** Cached aggregates of the 12 interim files (`01_build_cache.R`), with the Phase 1 filters of `survival.qmd` (13 doubled VA/MD/MO counties dropped, DC spelling, footer row). For year-end 2024 I used `exp_2024_stock_interim_alt_file.csv`, not the plain `exp_2024_stock_interim.csv` named in the task brief, because `survival.qmd` now defaults to `snapshot_2024 <- "alt_file"`. With it the cache reproduces the pipeline's state CY1 and CY2 exactly (26,367 state × pair × age cells, difference 0; `03_validate_and_steps.log`). The delivered 2024 file is cached as year `2024.1` for comparison only. The older `analysis/anomaly_check/*.rds` files date from 2026-11-23, before the December 2024 rebuild, so I did not reuse them. Scripts are `01`–`09` in this folder, logs are `*.log`, and tables are `*.csv`. Scripts `10`–`14` are follow-up checks made later on 2026-12-09 in an interactive session with the user; their results are in the section "Follow-up checks" below and in the lines marked *Follow-up* in the ranked list.

**Labels used below.** *Shown* means the data establish it. *Consistent with* means the data fit an explanation that I did not verify. *Unexplained* means neither.

## Summary

This follows the framing and wording of the user's email to colleagues of 2026-12-10, with corrections (state codes, the age range of the shares, and the split between fleet states and lease states). Details and sources are in the sections named in brackets.

Now that the biggest anomalies have been sorted out, this review looked into the remaining ones. The data is what it is, but several patterns can be explained by interesting and real state-specific quirks. As was done for TN 2014/15 and a few others, some of these real-world issues may require fixed effects in regression and ML modeling.

1. **Young-age outflows**, in OK, MO and MD, and also in MI, NJ and NY (items 1–6, F3, F5).
   1. *OK, MO, MD: fleets.* Likely due to rental and fleet companies such as Hertz and Enterprise (the company names are inferred from head-office locations; the data hold no owner name). In certain counties like Tulsa OK and St. Louis County MO, a highly disproportionate number of young registered vehicles are registered to organizations, not individuals: 42% of vehicles aged 1–3 in OK and 20% in MO, against about 9% nationally (58% and 27% at ages 0–3). Looking at those vehicles alone shows very different net survival patterns (organization rates of 46–73% a year at ages 1–3 in the three states). Because the numbers are large, these patterns dominate the state's net survival curve at young ages.
   2. *MI, NJ, NY: not fleets in the data.* Here the outflow is in individually registered vehicles, and organizations hold only 5–10% of young vehicles. It is concentrated in the Detroit metro counties and the New York City suburbs. It fits leased vehicles being returned and resold out of state (including automaker employee leases in Michigan), but the data have no lease flag, so this is not verified.
   3. An individual-only curve removes the dip in OK, MO and MD but runs above 100% at ages 1–2, because ex-fleet vehicles are sold to individuals in the same state. It changes almost nothing in MI, NJ and NY (F5).
   4. Online research shows OK has a special rental-fleet plate fee ($15, then $10 a year) and an excise-tax exemption for rental vehicles. This may help explain why rental car companies register their vehicles in OK; Dollar Thrifty's head office in Tulsa is another reason, and no source found ties the registrations to the fee. Other states also provide some incentives, but OK is the only one found that cuts the registration fee itself to a small flat amount (F4).
2. **Drop-offs at a fixed age**: MT at ages 11–13, MS 25–28, KS 35–38, ND 40–42 (items 7, 12, 20, 21; F1).
   1. These states allow owners of vehicles of a certain age to opt into an antique plate (MS, KS, ND) or pay a bit more for a permanent registration (MT, for any vehicle 11 years or older), and then these vehicles do not need to register again.
   2. Depending on how the state motor vehicle agencies report the data to Experian, this seems to cause apparent excess losses in registration in these states at these ages. The mechanism is inferred from the age match; many other states have antique plates and show no step.
3. **Sawtooth pattern by age**, most apparent in MO, somewhat in OR and AK, and also in IN and IL (item 13, F2).
   1. MO, OR and AK have two-year registration periods (optional in MO, and tied there to model-year parity).
   2. IN and IL register annually, but in some counties emissions testing is required every two years by model year. The sawtooth is confined to those counties (Lake and Porter in IN; ten Chicago and Metro East counties in IL).
   3. Depending on how the agencies report the data to Experian, this seems to create spikes and dips in registrations every two years. They average out over any two ages.

Many other swings and spikes are unexplained noise or possible data problems; a few are shown to be single files out of line (CO 2020, WV 2023 and 2024). But there are now explanations for some of the more noticeable quirks.

*Note for modeling (not in the email):* these are not plain state effects. The fixed-age steps are state × age terms, the sawtooth is state × model-year parity × calendar year, and the fleet outflows are state × young-age terms. TN 2014/15 is a different kind of problem: a coverage break in one file.

*Potential state factors (noted 2026-12-11 at the user's request; none tested here):* annual snowfall, safety inspection requirements, emissions inspection requirements, and registration fees. These are ordinary state variables, unlike the quirks above, and could enter the regression and ML models as state terms.

- Source: Gohlke (2022) compared them with average vehicle age by state, as a proxy for scrappage. His correlations with average age, read from his Figure I.1.2: snowfall −0.06, safety inspection −0.48, emissions inspection −0.40, registration fee (at age 12) −0.01.
- Snowfall and the registration fee show almost no correlation with average age. They stay on the list because average age is one number per state; an effect at particular ages (for example rust at old ages, or a fee that changes with age) would not show in it.
- Links to this review: emissions testing already appears in the data as the two-year sawtooth in the Indiana and Illinois testing counties (F2), and registration rules appear as the fixed-age steps (F1, F6) and the Oklahoma rental-fleet fee (F4).
- Same note added to the TRB paper's conclusions as a suggestion on 2026-12-11. The paper's methods text says climatic conditions were tried in the regressions and were not significant; whether that included snowfall is not known to me.
- Reference: Gohlke, D. 2022. "Distributions of Real-world Vehicle Travel." In *Vehicle Technologies Office Analysis Program 2021 Annual Progress Report*, DOE/EE-2611, 6–11. https://www.energy.gov/sites/default/files/2022-10/VTO_2021_APR_ANALYSIS_REPORT_FINAL_compliant.pdf

## Ranked findings (ages 1–15 first, then by vehicles affected)

### Young ages (1–15)

1. **New York, ages 1–4, dip at age 2 in every pair.** NY is 8 points below national on average over ages 1–4 (range 5.4 to 9.8 by pair), about 250,000 vehicles per pair. Its age-2 rate is 79–85% in 2014/15–2020/21 and 87–88% in 2021/22–2024/25, against 99% nationally.
   - *Data:* the dip is in individually registered vehicles (individual age-2 rate 83.4%; organisations are 4.7% of the stock). It appears in all classes (cars 81.7%, SUVs 83.3%, pickups 91.2%) and is deepest in the NYC suburbs: Richmond 59%, Nassau 70%, Westchester 76%, Kings 77%. Upstate counties are at 88–100%.
   - *Explanation (consistent with):* 36-month leases ending and the cars being resold out of state. The rise after 2021 fits lessees buying out their leases while used prices were high.
   - *Unexplained:* the data hold no lease flag, and Massachusetts, also a high-lease state, shows no dip.
   - No overlap with a documented coverage break.
2. **New Jersey, ages 1–4.** 6.2 points below national on average (3.6 to 8.0), about 120,000 vehicles per pair. The age-2 rate is 82–88%, rising to 91–92% from 2021/22.
   - *Data:* individual 94.8% and organisation 51% at age 2. Bergen 83% and Monmouth 89%, while the southern counties (Camden, Burlington, Atlantic) are above 100%.
   - Same reading as New York (consistent with lease returns). No break overlap.
   - *Follow-up:* the owner-type split above pools two coding periods. In the 2014–2016 files 37% of New Jersey's stock at ages 1–3 is coded organisation; in the pairs from 2017/18 it is 10% (see F3). The all-owner rate is not affected (90.3%, 92.2% and 90.2% at ages 1–3 in 2015/16, 2016/17 and 2017/18). With the later coding the dip is in individually coded vehicles (91.9% in 2017/18), which fits the lease-return reading.
3. **Michigan, ages 1–2.** 10.8 points below national (7.9 to 15.4), about 110,000 vehicles per pair.
   - *Data:* individual owners at 91% and 89% at ages 1 and 2, all classes. Concentrated in Detroit metro (Oakland 74.5%, Macomb 74.8%, Wayne 79.8%); western Michigan (Kent, Ottawa, Kalamazoo) sits at 106–111%.
   - *Explanation (consistent with):* short automaker employee and company leases ending and the vehicles being auctioned elsewhere. This is a hypothesis.
   - The Michigan 2016/17 bump at ages 3–7 (108%) is organisation-only, as already noted in `yearpair-review`.
4. **Oklahoma, ages 1–3.** Already explained by organisation/fleet registrations. Tulsa County holds 12% of the national organisation stock at age 0.
5. **Fleet-hub step in Missouri (also Maryland), age 1 low, age 2 high.** Missouri's all-owner median is 94.8% at age 1 and 103% at age 2.
   - *Data:* organisations hold 47% of Missouri's age-0 stock and 28% of its age-1 stock, and their rates are 57–59%. Individual rates are 108–109%. St. Louis County holds 3.9% of the national organisation age-0 stock, with a 48% rate at age 0.
   - *Explanation (consistent with):* rental fleets registered there and sold within and outside the state, the same mechanism as Oklahoma. Maryland is smaller (Baltimore County, 1.3%).
   - The mirror image, states gaining at ages 2–3, is Virginia (+4.6 points), Georgia (+4.3), Tennessee and Maryland. That fits them receiving off-lease and ex-fleet vehicles (hypothesis).
   - *Follow-up:* a screen of all states and counties (F3) finds Missouri is the only state near Oklahoma's pattern once the owner-type coding is consistent (pairs from 2017/18): all-owner rate 6.9 points below individual-only at ages 1–3, about 55,000 vehicles per pair, against 27 points and about 198,000 in Oklahoma. Maryland is next (−4.5 points, about 39,000).
6. **Florida (−2.5 points, about 86,000) and California (−1.1, about 62,000), ages 1–3.** Milder versions of item 1. Orange County, Florida holds 2.4% of the national organisation age-0 stock (consistent with rentals).
7. **Montana, ages 11–13: fixed-age step.** About 7–9 points below national at ages 11–12 (pooled 88.6% and 86.2% against 95.7% and 94.7%), recovering by age 14.
   - *Shown:* the dip is in all 11 pairs, both owner types (individual 88.6/86.2, organisation 94.8/91.4), all classes and all counties (county 10th–90th percentile 85–92%).
   - *Size:* a cohort crossing the step loses 16–31% more than national (15.7% in 2014/15, rising to 28–31% from 2021/22), about 6,000–11,000 vehicles per pair. Vehicles that leave do not return at later ages.
   - *Rule:* the age matches Montana's permanent registration, which owners may choose for light vehicles 11 years or older (MCA 61-3-562; it lapses when ownership changes).
   - *Consistent with:* permanently registered vehicles dropping out of the Experian counts. The mechanism is not verified (I did not check how Experian treats non-expiring registrations).
   - This is a registration-system feature, not scrappage and not a file break.
8. **Whole-curve offsets at ages 2–20** (state minus national, with the state's own usual offset removed; `offsets_ages2to20_by_state_pair.csv`, `fig5`). None passes the 4-point rule of the coverage-break list except the ones already on it.
   - **Texas** (no reversal of a single file):
     - *Size:* 2015/16 −1.8, 2016/17 −1.75, 2018/19 +2.9, 2019/20 +1.1 points. That is about 290,000, 290,000, 500,000 and 190,000 vehicles, the largest offsets outside the coverage breaks.
     - *Data:* individual owners, all classes, statewide (Harris +4.1, Dallas +6.0, Hidalgo +8.5 points in 2018/19).
     - *Snapshots:* Texas's share of national stock falls about 2% across the 2016 and 2017 files and rises about 4.6% across the 2019 and 2020 files.
     - *Unexplained:* a temporary undercount in the 2016–2018 files fits the data but is not shown.
   - **Maryland** 2019/20 +2.9 and 2020/21 +5.75 points (about 200,000 vehicles in 2020/21). Individual owners, all classes, every county (+3.4 to +6.4). The timing matches Maryland's COVID order, which kept registrations expiring from March 2020 valid until 30 June 2021. But there is no matching drop afterwards: Maryland's share then follows its earlier trend of about −1% a year. So it is only partly consistent with that order. Unexplained.
   - **Michigan** 2018/19 −2.7 points (about 170,000). 41% of the deviation is in Oakland County (−8.4 points), mostly cars. Unexplained.
   - **Pennsylvania** 2014/15 −3.5 and **New Jersey** 2014/15 −3.2 points, partly reversed in 2015/16 (+1.5, +1.3). Statewide, organisation and individual owners. 2014/15 is also the pair inflated nationally by the Tennessee break (about +0.6 points to national). This is a one-file shift around the 2014/2015 files. Unexplained.
   - **Minnesota** 2021/22 −3.4 points (individual owners, cars −4.7; Twin Cities counties). The 2022 file is −4.1% in Minnesota's share and does not reverse. Unexplained; Minnesota's registration-system switch (MNDRIVE, November 2020) does not line up.
   - **Oregon** 2019/20 −4.0 points (individual owners, cars −5.5; Multnomah, Washington and Clackamas −5 to −6), then +1.4. Consistent with registrations lapsing in the Portland emissions-test area in 2020 (hypothesis, not checked).
   - **Smaller:** Tennessee 2017/18 +3.6 (Shelby, Davidson; 2018 file +3.8% share, no reversal); Missouri 2019/20 −2.2 and 2021/22 −2.2 followed by +2.1; Georgia 2020/21 +2.0 (Bibb County +16.5); Washington 2016/17 +2.4.
9. **"Offset in later years" is national, not state-specific.** 2022/23–2024/25 sit above most states' other pairs: 63%, 94% and 75% of states are above their own median at ages 2–20, against 18–47% before.
   - *National rate:* ages 2–20 is 95.8%, 96.8% and 96.0% (94.9–95.5% before); ages 21–35 is 91.0%, 93.1% and 91.3% (87.8–89.2% before). Measured against each pair's own national rate, the state offsets disappear.
   - *Explanation (consistent with):* lower losses since 2022 (`covid-era-survival`). For 2023/24 it is also consistent with the 2023 file's estimated, not known, as-of date of about March 2024, which would make that interval shorter than a year. Under the 2026-12-09 decision this is not treated as a data problem.

### Ages 16 and over

10. **Northeast and Great Lakes valley, ages 15–25: persistent shape.** Below national in all 11 pairs and all three classes in Maine, Vermont, New Hampshire, Massachusetts, Rhode Island, New York, Pennsylvania, Michigan, Wisconsin, Ohio and Illinois. Connecticut, New Jersey and Minnesota are below in 9–10 of 11.
    - *Size (median by class):* Maine −6.7 to −9.0, New York −4.2 to −7.5, Michigan about −4.3 points. Pickups are the deepest in New England.
    - The West is above: California +4.8 to +6.8, Idaho, Wyoming, Oregon and Washington +2 to +4 (`valley_ages15to25_by_class.csv`).
    - *Explanation (consistent with):* real behaviour (corrosion from road salt, inspection regimes, used-vehicle exports). It is not a single-file problem.
11. **California, flat curve and a model-year floor.**
    - **Flat curve (unexplained).** California is above national by 6.0 points at ages 15–25 (4.0 to 8.2 by pair, about 500,000 vehicles per pair) and by 6.4 points at ages 26–33. *Data:* every pair, class and owner type, and every county (92.6% San Francisco to 102% Imperial, against about 88% elsewhere). California's share of national stock rises with age: 11–12% at ages 1–15, 15% at 16–20, 21% at 21–25 and 25.5% at 26–30 in the 2025 file, and it rises over time. This could be real long vehicle life or registrations kept on file longer; these files cannot tell the two apart. `viod-decomposition` noted the same at ages 15–25.
    - **Model-year floor (shown, cause unknown).** The California files hold almost no light-duty vehicles of model year 1984 and older: about 150–650 per model year in every file, 0.2% of national, against 22% of model years 1986–1991. Model year 1985 is only partly present and grows from 7,000 (2014) to 16,800 (2025). This is in all classes, including CLT_2b and "exclude".
    - *Effect of the floor:* California's rates beyond age y1−1985 rest on a few hundred vehicles, which explains its spikes past about age 30 in the figure. National old-age rates also leave out California's pre-1985 fleet, implied at about 0.2–0.8 million vehicles depending on the assumed share.
12. **Mississippi, ages 25–28: fixed-age step** (the user wrote age 15; there is no break at ages 10–20, where Mississippi tracks national within 1–3 points in every pair).
    - *Data:* rates 78.5%, 71.4%, 78.1% and 81.4% at ages 25–28 against about 89–91% nationally, in all 11 pairs, both owner types, all classes and all 81 counties (10th–90th percentile 71–82%).
    - *Size:* 23–37% extra loss across the step, about 2,900–6,600 vehicles per pair.
    - *Rule:* the age matches Mississippi's antique plate at 25 years, issued in place of regular plates and exempt from ad valorem tax. *Consistent with* such vehicles leaving the counts, as in Montana.
13. **Missouri sawtooth, ages 3–30.**
    - *Shown:* the low ages are the model years whose parity matches the calendar year of the second file. That fits Missouri's two-year registration, available only for even model years in even years and odd in odd (RSMo 301.147).
    - *Phase:* because the losing parity alternates with the calendar year, the pattern is fixed in age (odd Age1 low) in normal pairs, at 0.9–1.5 points even minus odd. The task's guess that the high and low ages swap every pair holds by model year, not by age.
    - *Departures:* the phase reverses in 2019/20 and 2020/21 (−7.0 and −4.9 points) and is about 4 times larger in 2023/24 (+5.1). Both owner types.
    - The reversal is unexplained: Missouri's documented COVID extension covered only March and April 2020 expirations, to May and June 2020. The 2023/24 amplitude is consistent with that interval being shorter than a year, which is an inference.
    - Smaller sawtooths that are fixed in age: Oregon +1.2 to +2.9 points (two-year renewals after a four-year first registration), Alaska +0.3 to +3.0, Indiana +0.5 to +1.4, and Illinois with the opposite phase, −0.1 to −1.9.
    - *Follow-up (F2):* Oregon and Alaska register for two years as the standard term. Indiana and Illinois register annually; their sawtooth is *shown* to sit only in the counties with emissions testing every other year by model-year parity (Indiana: Lake and Porter, +9.7 points, 11 of 11 pairs, rest of state 0.0; Illinois: ten Chicago and Metro East counties, −1.2 points, 11 of 11 pairs, rest of state 0.0). Illinois's opposite sign is still unexplained.
14. **Colorado 2019/20 up, 2020/21 down, ages 28–47** (the user's "shooting down and up"): +7.9 then −8.0 points.
    - *Shown, data artifact:* the 2020 file holds 11% more model-year-1990-and-older vehicles than 2019 (141,000 against 131,000). Model years 1967–1983 are up 17–61%, and the 2021 file falls below 2019.
    - Cars only (Compact and Midsize +10,000; pickups, SUVs and CLT_2b flat), so it is not class re-coding. Individual owners, all counties (Jefferson, Weld, Larimer, Arapahoe, Denver).
    - One file is out of line and reverses. Cause unknown.
15. **West Virginia 2022/23 +52, 2023/24 +14, 2024/25 −21 points at ages 28+.**
    - *Shown, data artifact:* the 2023 file has 33% more model-year-1990-and-older vehicles (26,300 to 35,100), the 2024 file 37,600, then 28,100 in 2025. Cars of model years 1973–1987 roughly double (×1.5–2.1) and fall back (×0.5–0.6) in 2025.
    - Statewide (Kanawha 10% of the jump), individual owners. About 9,000–11,000 vehicles.
16. **Idaho: 2016/17 −24, 2017/18 −15 and 2020/21 +25 points at ages 28+.** The 2017 file has 20% fewer model-year-1990-and-older vehicles (108,000 to 86,000), in all classes and all counties, with a partial recovery in the 2021 file (+5%). This is a level shift, not a one-file reversal. Unexplained.
17. **Oregon, 2024/25 at ages 35+** (the user's "OR valley", down to 76%). The 2025 file has 14% fewer model-year-1990-and-older vehicles; Oregon's share of national falls 10%. All classes and counties. It is the last file, so whether it reverses cannot be seen. The 2024 alternative and delivered files agree here (106,000 and 109,000). Oregon 2019/20 above 100% past age 35 goes with a one-off rise of old organisation vehicles in the 2020–2021 files (2,300 to 4,000 and back to 2,000).
18. **Wyoming bumps at ages about 29–38: 2017/18 at 102–112%, 2019/20 at 77–88%.** Old individual cars rise 12% in the 2018 file (7,900 to 8,800), led by Laramie County, and fall 27% in the 2020 file (8,100 to 5,900) across all counties. These are file-level swings of 1,000–2,000 vehicles; cause unknown. Wyoming also has model years 1976, 1979 and 1984 at about twice their neighbours' counts in every file. That makes neighbouring-age counts jagged but does not change rates, since it is stable across files.
19. **Illinois at ages 28+:** 2015/16 −11, 2018/19 +8.8, 2020/21 −10.2 and 2023/24 +5.9 points. Old-vehicle counts swing by file: +2% in 2019 while national fell, −17% in 2021, and +6.5% in the 2024 alternative file (the delivered 2024 file had −1%). Statewide, led by Cook County. Unexplained.
20. **Kansas, ages 35–38: fixed-age step.** Rates 85.3%, 80.9%, 85.6% and 87.1% against about 94% nationally, in all pairs, owner types and classes. 12–29% extra loss, about 300–1,100 vehicles per pair. The age matches Kansas's antique plate (more than 35 years old, one-time fee, no annual renewal while the owner keeps it).
21. **North Dakota, ages 40–42: fixed-age step.** Rates 78.9%, 83.4% and 86.8% against 95–96% nationally. 19–43% extra loss, about 100–400 vehicles per pair. The age matches North Dakota's antique category at 40 years.
22. **Washington.** The old-vehicle share falls steadily (2021/22 −8 points at ages 28+; the 2022 file has 18% fewer old vehicles). Unexplained; could be real.
23. **District of Columbia.** At ages 28–42 DC has 30–700 vehicles per age, so ±4–15 points is sampling noise. The 2016/17 young-age spike is organisation SUVs (already known).

### Already-documented coverage breaks (confirmed, not re-derived)
These match the figure and the heatmap (`fig5`): Tennessee 2014/15, New Mexico 2015/16–2016/17, Alaska 2022/23, South Dakota 2022/23–2024/25 and Rhode Island 2024/25. Mississippi's two delivered-file-only rows do not show with the alternative 2024 file, as expected. The Montana, Mississippi, Kansas and North Dakota steps are not coverage breaks: they appear in every pair.

## Follow-up checks (2026-12-09, interactive session)

These were made after the scheduled run, in answer to the user's questions. Rules were looked up by web search (sources at the end); where a rule could not be confirmed as current law this is said. Scripts `10`–`14`. F4, F5 and F6 were added on 2026-12-10: F4 and F6 are web lookups only, F5 uses script `15`.

### F1. Registration rules behind the fixed-age steps (items 7, 12, 20, 21)

| State | Age | Rule | Ends when |
|---|---|---|---|
| Montana | 11+ years | Optional permanent registration for any light vehicle: a base fee plus five times the local option tax, then no further registration fees (MCA 61-3-562) | The vehicle changes owner; the new owner registers afresh |
| Mississippi | more than 25 years | Antique plate with no date, valid without renewal while the automobile exists, for a one-time $25 in place of the annual licence tax and registration fees; exempt from all ad valorem taxes; no limit on use stated (Miss. Code 27-19-47) | Title transfers: the owner surrenders the plate |
| Kansas | more than 35 years | Antique plate with lifetime registration for a one-time $40 fee; property tax is still due each year (K.S.A. 8-166; Kansas Department of Revenue) | The original owner no longer owns it |
| North Dakota | 40+ years | Antique vehicle may be permanently registered for $10; not for routine business or farm use (NDCC 39-04-10.4) | Not stated in the text found |

- In all four states the owner pays once and the registration then has no expiry while that owner keeps the vehicle. Montana differs in kind: it is not a collector plate, and any daily-use vehicle qualifies at 11 years, which is why its step is at a young age and involves thousands of vehicles per pair.
- The rules are optional, which fits a partial step (16–31% extra loss in Montana, 23–37% in Mississippi) and not a cliff.
- *Mississippi re-checked 2026-12-10:* the section text current as of January 2025 keeps "valid without renewal as long as the automobile is in existence"; the renewal every fifth year in the same section applies only to personalised antique plates (owner-chosen letters or numbers), at no fee. *Not confirmed as current law:* the Montana fee amount ($87.50) is from older text; one Kansas county page (Sedgwick) mentions a $17 annual fee, which conflicts with the state page; a 2021 North Dakota bill draft shows a 35-year threshold alongside 40.
- *Mechanism (consistent with, not verified):* Experian builds its counts from state registration records, so a vehicle with no renewal transactions may look lapsed and be dropped, or the state may hold these plates in a record type that is not passed on. How Experian treats non-expiring registrations was not checked.
- *Against over-reading it:* many other states have antique plates at about 25 years and show no step in the figure, so the effect must depend on how each state reports, not on the rule alone.
- If the reading is right, these steps are vehicles leaving the registration file while still in use. They are not scrappage and not migration.

### F2. Sawtooth by age: registration term and emissions-test schedule (item 13)

**Missouri rule.** Two-year registration is optional (the fee is doubled). Under RSMo 301.147 even model years on two-year registration renew in even calendar years and odd in odd. The safety inspection follows the same schedule (RSMo 307.350), with newer, lower-mileage vehicles exempt. In any calendar year only one parity of model years has two-year registrations coming due, so that parity takes about two years of exits in one year. Nothing leaves the file permanently; the losses are bunched into alternate years and average out over any two ages.

Missouri, even-age minus odd-age (points, ages 3–30; `sawtooth_parity_by_pair.csv`):

| Year-pair | Size | Pattern |
|---|---|---|
| 2014/15 to 2018/19 | +0.9 to +1.5 | As the rule predicts (odd Age1 low) |
| 2019/20 | −7.0 | Reversed; the whole Missouri curve also sits about 2 points below national |
| 2020/21 | −4.9 | Reversed |
| 2021/22, 2022/23 | −0.3, +0.6 | Nearly absent |
| 2023/24 | +5.1 | Right direction, about four times the usual size |
| 2024/25 | +0.5 | Back to normal |

The 2019–2021 reversal looks as if each parity's exits appeared about a year late in those files. That would fit a change in how long lapsed registrations stayed on the file, but this is a reading, not something the data establish.

**Other states.**

| State | Registration term | What ties exits to alternate years |
|---|---|---|
| Oregon | Two years is standard; a brand-new vehicle gets four years first, then two-year renewals | The term itself |
| Alaska | Two years is standard | The term itself |
| Indiana | Annual | Emissions testing in Lake and Porter counties only: even model years tested in even years, odd in odd; the four newest model years are exempt |
| Illinois | Annual, with an optional two-year term that must line up with the emissions cycle (625 ILCS 5/3-414.5) | Emissions testing in the Chicago and Metro East areas: even model years in even years, odd in odd |

County check for Indiana and Illinois (`10_sawtooth_by_county_group.R`, `sawtooth_by_county_group_IN_IL.csv`; same measure, median over 11 pairs):

| Group | Sawtooth (points) | Pairs with the same sign | Stock at ages 3–30 (million) |
|---|---|---|---|
| Indiana: Lake and Porter | +9.7 (range +6.4 to +19.2) | 11 of 11 | 0.43 |
| Indiana: rest of state | 0.0 | 5 of 11 positive | 4.23 |
| Illinois: ten testing counties | −1.2 (range −0.1 to −3.0) | 11 of 11 | 5.16 |
| Illinois: rest of state | 0.0 | 5 of 11 positive | 2.53 |

- *Shown:* the Indiana and Illinois sawtooths are confined to the emissions-testing counties. Indiana's statewide 1 point is a 10-point sawtooth in two counties diluted by the rest of the state. In Lake and Porter the low ages are the model years due for a test in the second file's year, the same direction as Missouri.
- *Unexplained:* Illinois runs the other way (the low ages are the model years tested the year before). A lag between a failed or skipped test and the registration leaving the file would fit; not checked.
- *Limits:* the Illinois group is whole counties (Cook, DuPage, Lake, Kane, Kendall, McHenry, Will, Madison, St. Clair, Monroe), some of which are only partly in the testing area. A 2025 Indiana law (SEA 103) aims to phase the Indiana programme out. Alaska also has optional permanent registration for vehicles 8 years and older in some boroughs (AS 28.10.155); this was not looked at in the data.

### F3. Organisation and fleet registrations at young ages (items 2–6)

**The owner-type coding changes in the 2017 file** (`13_owner_type_step_2017.R`). National vehicles aged 1 or younger coded organisation fall from 6.85 million (2016 file) to 5.19 million (2017 file), while individual rises from 28.1 to 29.4 million. Nine states lose more than 30% of their young organisation count in that one file: Connecticut, Indiana, Massachusetts, Minnesota, New Jersey, New Mexico, Rhode Island, South Dakota and Wyoming. Together they lose 1.18 million organisation vehicles and gain 1.13 million individual ones.

| State | Organisation, 2016 → 2017 file (thousand, aged ≤1) | Individual, 2016 → 2017 file |
|---|---|---|
| New Jersey | 758 → 185 (−76%) | 509 → 1,120 (+120%) |
| Massachusetts | 339 → 77 (−77%) | 440 → 682 (+55%) |
| Minnesota | 180 → 49 (−73%) | 309 → 377 (+22%) |
| Indiana | 163 → 60 (−63%) | 375 → 471 (+26%) |
| Rhode Island | 54 → 11 (−79%) | 56 → 98 (+76%) |

- *Shown:* this is a swap between owner types, in every county of those states at once, not fleets moving. It extends the swaps already recorded in `yearpair-review` (New Jersey and Rhode Island 2017, New Mexico 2016, Oklahoma 2021) to Massachusetts, Minnesota, Indiana and, less clearly, Connecticut (its organisation count had already halved in the 2016 file).
- *Effect:* all-owner rates are unaffected (New Jersey ages 1–3: 90.3%, 92.2%, 90.2% in 2015/16–2017/18). Owner-type rates for 2016/17 are not usable in these states (New Jersey individual 138.8%, organisation 22.0%; Indiana 120.0% and 39.2%). Any owner-type result pooled over all pairs mixes the two codings.
- *Consistent with (not verified):* personally leased vehicles, registered to the lessor, being coded organisation up to the 2016 file and individual afterwards.
- Michigan is a different pattern: its young organisation count roughly doubles in the 2019–2021 files in the three automaker counties (Oakland 80,000 → 120,000, Macomb 23,000 → 54,000, Wayne 24,000 → 47,000) and falls back by 2024. Unexplained.

**Fleet-hub screen by coding period** (`14_fleet_hubs_from_2017.R`, `fleet_hubs_by_state_by_coding_period.csv`; ages 1–3; "gap" is the all-owner rate minus the individual-only rate). The screen pooled over all 11 pairs (`11_fleet_hubs.R`) overstates New Jersey, Massachusetts, Rhode Island and Minnesota because of the coding step; use this table.

| State | Pairs 2017/18–2024/25: organisation share | Organisation rate | Individual rate | Gap (points) | Vehicles per pair |
|---|---|---|---|---|---|
| Oklahoma | 45.5% | 45.6% | 105% | −27.2 | about 198,000 |
| Missouri | 19.3% | 69.9% | 106% | −6.9 | about 55,000 |
| Hawaii | 16.8% | 70.7% | 100% | −5.0 | about 9,000 |
| Maryland | 14.8% | 73.1% | 104% | −4.5 | about 39,000 |
| Utah | 10.6% | 71.4% | 108% | −3.9 | about 15,000 |
| Illinois | 10.4% | 73.9% | 102% | −3.0 | about 51,000 |
| Michigan | 10.1% | 63.8% | 93% | −2.9 | about 43,000 |

In the two pairs with the old coding (2014/15–2015/16) the gaps were Oklahoma −22.7, New Jersey −18.8, Connecticut −13.5, Rhode Island −12.6, Massachusetts −11.2 and Missouri −8.1. By ages 4–6 the gap is under 1 point everywhere except Oklahoma (−2.2, all pairs pooled).

**Counties holding an outsized share of the nation's young organisation vehicles** (2025 file, aged ≤1; share of national organisation stock at least four times the share of individual stock; `12_fleet_hub_counties_over_time.R`):

| County | Organisation vehicles | Share of national organisation | Share of national individual | Candidate owners (inference from head-office location; the data hold no owner name) |
|---|---|---|---|---|
| Tulsa, Oklahoma | about 625,000 | 12.8% | 0.16% | Dollar Thrifty, owned by Hertz since 2012 and based in Tulsa (confirmed). Oklahoma has a flat rental-fleet plate fee of $15, then $10 a year, valid until the vehicle leaves the fleet (47 O.S. 1120.1). No source found for which companies register there. |
| St. Louis County, Missouri | about 162,000 | 3.3% | 0.28% | Enterprise Holdings (Enterprise, National, Alamo) and Enterprise Fleet Management; St. Louis address confirmed for the fleet arm |
| Orange, Florida | about 147,000 | 3.0% | 0.56% | Rental fleets serving Orlando airport; no single head office |
| Oklahoma County, Oklahoma | about 89,000 | 1.8% | 0.20% | Hertz administrative centre in Oklahoma City (from memory, not checked); the count doubled between the 2015 and 2016 files |
| Fulton, Georgia | about 78,000 | 1.6% | 0.33% | LeasePlan USA, Alpharetta (from memory; search did not confirm) |
| Virginia Beach, Virginia | about 53,000 | 1.1% | 0.13% | Unknown |
| Denver, Colorado | about 48,000 | 1.0% | 0.19% | Unknown |
| Jefferson, Louisiana | about 23,000 | 0.5% | 0.11% | Unknown |
| Midland, Texas | about 16,000 | 0.3% | 0.08% | Unknown |

Other counties with a likely fleet owner but a lower concentration: Baltimore County, Maryland (about 47,000; Element Fleet, formerly PHH Arval, in Sparks, from memory and not confirmed); Burlington, New Jersey (about 27,000; ARI/Holman, Mount Laurel, confirmed; it fell only from 89,000 to 68,000 across the 2017 coding step, unlike the rest of New Jersey); DuPage and Cook, Illinois (Emkay in Itasca and Wheels in Des Plaines, both confirmed, and O'Hare rentals); Oakland, Michigan (about 67,000; automaker company and employee-lease vehicles, a guess); Lee, Florida (about 38,000, up from about 5,000 before 2022; Hertz moved its head office from Park Ridge, New Jersey to Estero in Lee County, announced 2013).

Counts by file year: St. Louis County falls from 276,000 (2018 file) to 71,000 (2022) and recovers to 162,000–172,000, which fits rental fleets shrinking during the vehicle shortage. Tulsa stays between 517,000 and 770,000 in every file. Organisation rates at ages 0–1 in these counties are 42–47% a year in Tulsa, St. Louis County, Orange and Virginia Beach, consistent with rental vehicles being sold within a year or two and re-registered elsewhere.

### F4. Rental-fleet registration and tax rules by state (web search, 2026-12-10)

Looked up to see whether state rules could explain why young organisation vehicles concentrate in a few counties (F3). Everything here is from search-result summaries of the pages listed under sources; the pages were not read in full and the rules were not confirmed as current law. No data check was made.

**Oklahoma.**
- *Registration fee:* each rental vehicle pays $15 for the first year and $10 for each later year, in place of the normal fee schedule, and the plate is valid until the vehicle is permanently withdrawn from the owner's rental fleet (47 O.S. 1120.1). A 2025–26 bill (SB 1108) would amend the section; whether it passed was not checked.
- *Paperwork:* Service Oklahoma Form 722 is the affidavit for titling and registering rental vehicles. The owner swears the vehicle is used only as a rental and gives a rental tax permit number.
- *Purchase tax:* vehicles rented for no more than 90 days at a time are titled exempt from the motor vehicle excise tax; renters pay a 6% rental tax on each rental instead (68 O.S. 2110). If the company sells the vehicle less than a year after the title is issued, it owes the excise tax plus a 20% penalty.
- *Scope:* the special fees cover rental passenger vehicles and light trucks; larger rental trucks register commercially.

**Other states.**

| State | Registration | Purchase tax |
|---|---|---|
| Missouri | Companies renting or leasing at least 3,500 vehicles can be "registered fleet owners" with special plates and calendar-year or two-year registration (RSMo 301.032; 12 CSR 10-23.550) | Not found |
| Maryland | Rental fleet plates for companies with five or more rental vehicles, from October 2025 | Exempt from titling tax since 1993, with a higher tax on rentals (11.5% in a 2021 document); replaced from July 2025 by a 3.5% rental-vehicle excise tax |
| Virginia | Rental plates; title marked "Used as Daily Rental" | Exempt from motor vehicle sales and use tax if used under 12 months; 4% tax plus 2% fee on rentals |
| Utah, Idaho | Fleet decals valid for the life of the vehicle while it stays in the rental fleet (Idaho: fleets over 25) | Not found |
| New Hampshire | Rental fleet programme for 50 or more vehicles, common expiry date | Not found |
| New Jersey | Rental fleet registered in the company's name, for vehicles based in New Jersey | Not found |
| Kansas | Fleet rules for owners registering more than 250 vehicles | Not found |
| Tennessee | A $4 handling fee per rental unit (a charge, not a discount) | Not found |
| Florida | The statute has sections on rental companies and permanent fleet registration (320.05, 320.0657); only the table of contents was found | Not found |

- Most states found have a fleet programme or a purchase-tax exemption paid for by a tax on rentals. Oklahoma is the only one found where the registration fee itself is cut to a small flat amount.
- Rental companies can split registration across states in proportion to revenue under the International Registration Plan (Kansas legislative testimony, 2024). So where a fleet is registered is partly a company choice, not where the vehicles are driven.
- *Inference, not shown:* that the Oklahoma fee is why Tulsa County holds 12.8% of the nation's young organisation vehicles. No page found says rental companies register in Oklahoma because of the fee; one travel blog says registration cost differences matter across a large fleet without naming Oklahoma. Missouri's 3,500-vehicle threshold fits a company the size of Enterprise, but no source names it.
- *Relevant to later files:* Maryland's July 2025 tax change could shift where fleets title vehicles, which would show in the 2025 file and later ones. Not checked in the data.
- *Lead not followed:* Service Oklahoma's annual vehicle registration reports (2018 and 2019 turned up) may give counts of rental registrations, which could be compared with the organisation counts for Tulsa and Oklahoma counties.
- Nothing was found for Georgia, and no state-by-state comparison of rental registration costs was found.

### F5. Individual-only rates in the states with young-age outflows (2026-12-10)

Question: does the rate for individually registered vehicles alone look more normal than the all-owner rate in these states? `15_individual_only_young_ages.R`, `individual_only_young_ages.csv`, `fig6_individual_only_young_ages.png`. Year-pairs 2017/18 to 2024/25 pooled (consistent owner-type coding, F3).

Individual-only is not a closed group: vehicles pass from organisations to individuals. Its national rate is therefore above 100% at the youngest ages (111.1%, 102.4% and 100.5% at ages 0, 1 and 2, against 104.6%, 98.6% and 99.0% for all owners). Each state is compared with the national rate of the same owner group.

| State | Age-1 rate, all owners | Age-1 rate, individual only | Age-2 rate, all owners | Age-2 rate, individual only | Ages 1–4 vs national, all owners (points) | Ages 1–4 vs national, individual only (points) |
|---|---|---|---|---|---|---|
| Oklahoma | 64.9% | 107.6% | 86.1% | 106.7% | −17.2 | +3.5 |
| Missouri | 93.7% | 107.1% | 102.0% | 107.1% | +0.1 | +3.9 |
| Maryland | 94.3% | 100.1% | 103.3% | 108.5% | −0.4 | +1.6 |
| New York | 94.5% | 95.5% | 83.7% | 83.8% | −7.8 | −9.3 |
| New Jersey | 95.7% | 97.4% | 87.5% | 88.2% | −6.0 | −6.6 |
| Michigan | 88.4% | 92.1% | 86.6% | 89.4% | −6.7 | −5.7 |
| Florida | 98.3% | 100.0% | 94.7% | 95.2% | −2.3 | −3.3 |
| California | 98.6% | 100.8% | 96.3% | 97.2% | −1.4 | −2.1 |

- *Shown, fleet states (Oklahoma, Missouri, Maryland):* the individual-only curve has no dip, but it overshoots to 107–108% at ages 1 to 2, about 5 to 8 points above the national individual-only rate. From about age 4 the two curves agree and sit on the national line. *Consistent with* ex-fleet vehicles being sold to individuals in the same state.
- *Shown, lease states (New York, New Jersey, Michigan):* the individual-only curve is nearly the same as the all-owner curve, because the dip is in individually registered vehicles. Against the national individual-only rate New York's gap is slightly larger (−9.3 against −7.8 points).
- *Florida and California:* no real change.
- *Chained from age 1 through 10* (product of the ten pooled rates): Oklahoma 40% for all owners and 100% for individual only, against national 81% and 88%; Missouri 81% and 109%; New York 49% and 50%. Neither version is a usable lifetime curve for a fleet state: the all-owner curve counts fleet disposals as losses, and the individual-only curve counts ex-fleet purchases as gains.
- New York also stays about 3 points a year below national at ages 5 to 15 in both versions (−3.2 and −3.3), so its low curve is not only a young-age effect (see item 10).
- *Limit:* Missouri's all-owner deviation at ages 1–4 nets to about zero only because the age-1 loss (−5.0 points) is offset by gains at ages 2 and 3 (+3.0, +2.2).

### F6. Antique-plate and permanent-registration rules in all states (web search, 2026-12-10)

Looked up to see which states have rules like the four in F1. One row per programme, with age threshold, term, fee and a source link, is in `state_antique_permanent_registration_rules.csv`. Everything is from search-result summaries (Mississippi's section was read in full); fees may be out of date. The least certain rows are Arkansas, Georgia, Illinois, Iowa, Louisiana, Maryland, Massachusetts and Utah.

**Permanent registration for ordinary vehicles (no collector-use limit).**

| State | Age | Cost | Notes |
|---|---|---|---|
| Montana | 11+ years | Regular fee plus five times the local option tax | Ends on ownership change (F1) |
| Alaska | 8+ years | Regular fees plus $25 | Only in the unorganized borough and municipalities that opted in: Fairbanks North Star and Matanuska-Susitna from March 2015, Kenai Peninsula from July 2017, also Sitka, Northwest Arctic and Ketchikan (2026); Anchorage is listed for trailers only |

Wyoming has considered the same (bills for vehicles in their 11th year in 2023 and their 15th year in 2025); the 2023 bill failed and the outcome of the 2025 bill was not found.

**Antique or collector plates that never need renewal (one-time fee).** Age threshold in years, fee in brackets: Alabama 30 ($10, exempt from ad valorem tax), Delaware 25 ($25), Kansas 35 ($40), Kentucky 25, Louisiana 25 or 35 (sources conflict; $25), Minnesota 20 ($25 plus $150), Mississippi 25 ($25, exempt from ad valorem tax), Missouri 25 ($25.25), Montana 30, Nebraska 30 ($72.20), North Dakota 25 ($60) and 40 ($10), Ohio 25 ($10), Oregon 25 ($100), Pennsylvania 25 ($75), South Dakota 30 ($10), Tennessee 25 ($32.75), Virginia 25 ($50), Washington 30 ($35), Wisconsin 20 ($50 plus twice the annual fee), Wyoming 25.

**Renewed, usually at a reduced fee.** Annual: Arizona, California, District of Columbia, Florida, Georgia, Indiana, Iowa, Maine (35 years), Nevada, New York, Vermont, West Virginia ($2 a year). Multi-year: Rhode Island (two years), New Jersey (three), Colorado, New Mexico (35 years) and Texas (five), Michigan and Oklahoma (ten). Term not confirmed: Connecticut (20 years), Massachusetts, New Hampshire, North Carolina (30 years), South Carolina, Utah. Other thresholds: Arkansas 45 years, Hawaii 35, Idaho 30, Maryland model year 1999 or older since July 2025.

**What this says about the fixed-age steps.**
- About 20 states have a non-expiring antique plate, most at 25 or 30 years, but only Mississippi, Kansas and North Dakota show a step in the figure. The rule alone does not predict a step.
- *Consistent with (not checked):* uptake differs because most of these plates limit use to exhibitions, club events or weekends (for example Tennessee, Virginia, South Dakota at 4,000 miles a year), while Mississippi states no use limit and adds a full ad valorem tax exemption. Kansas, by contrast, still charges property tax each year and requires an unaltered vehicle, yet shows a step.
- Montana and Alaska are the only two where a daily-use vehicle can stop renewing. Montana shows the step (item 7). Alaska was not checked at age 8; its opt-in areas began in 2015 and 2017, so any step should appear from those years on and only in those boroughs.
- Not checked in the data: whether Alabama, Missouri, Ohio, Pennsylvania, Virginia or the other non-expiring states show a smaller step at their thresholds.

## Suggested treatments (options only; none applied)

- **Registration-rule steps (Montana 11–13, Mississippi 25–28, Kansas 35–38, North Dakota 40–42).**
  - (a) Leave as is and add a footnote that these are exits to permanent or antique registration, not scrappage.
  - (b) Keep a separate `state_registration_rules.csv` (state, ages, rule) and, in state curves, replace rates at those ages with the state's neighbouring-age level times the national age profile.
  - (c) Leave them in net-flow work but out of state lifetime estimates.
  - They do not belong in `state_year_coverage_breaks.csv`, which is about single files.
- **Old-age single-file artifacts (Colorado 2020; West Virginia 2023 and 2024; possibly Wyoming 2018 and 2020 and Illinois).**
  - (a) Add age-restricted rows to the coverage-break list. This needs a new `min_age` column; for example Colorado 2019 and 2020 and West Virginia 2022–2024 at ages 28+.
  - (b) Or replace those state × pair rates at ages 28+ with the state's median over pairs.
  - (c) Or leave as is and clip the plot.
- **Idaho 2017 and Oregon 2025 old-vehicle drops.** Level shifts with no reversal (or no later file yet). Leave and footnote; recheck Oregon when a 2026 year-end file exists.
- **Whole-curve offsets at young ages** (Texas 2015–2019, Maryland 2019/20–2020/21, Michigan 2018/19, Minnesota 2021/22, Pennsylvania and New Jersey 2014/15, Oregon 2019/20). All are below the 4-point rule. Leave, or list as "watch" state-years in the coverage-break file with no effect on calculations.
- **California.**
  - State in the paper that the California files carry no vehicles of model year 1984 and older.
  - Suppress California rates at ages ≥ y1−1985 in plots.
  - Treat the flat curve as unresolved, or check it against California DMV published registration counts by model year.
- **Missouri sawtooth.** Smooth state curves with a two-age average for display, or leave (it averages out over two ages).
- **Indiana and Illinois sawtooth (F2).** Confined to the emissions-testing counties; same options as Missouri at state level. County-level work in Lake and Porter (Indiana) needs the two-age average.
- **Owner-type coding step in the 2017 file (F3).** For individual-only or organisation-only results: (a) leave 2016/17 out for the nine states named in F3; (b) or report owner-type results from 2017/18 on; (c) add the extra states to the owner-type swap list in `yearpair-review`. All-owner results need nothing.
- **DC and small states at old ages.** Suppress cells with CY1 below about 500 or pool ages 25+ into bands.
- **Young-age lease and fleet dips (New York, New Jersey, Michigan, Oklahoma, Missouri).** These are real net flows of young vehicles in the data. Leave them in, and show individual-only curves where fleets dominate (as already done for Oklahoma). By the F3 screen the next candidates for an individual-only curve are Missouri and then Maryland; New Jersey and Massachusetts do not need one from 2017/18 on. F5 qualifies this: an individual-only curve removes the dip in the fleet states but runs above 100% at ages 1 to 2, and it does nothing for New York, New Jersey or Michigan. An alternative for state lifetime curves is to start the chained curve at about age 4, where the two versions agree.

## Not checked
- Kestrel make/model detail (`/scratch/ayip/viod_parquet`) was not used. Local files explained the old-age jumps by file and class, and make/model would only say which models were added in Colorado 2020 and West Virginia 2023.
- How Experian treats permanent, antique or expired registrations was not checked, so the fixed-age mechanism is an inference from the age match alone.
- Lease status (no flag in the data); state DMV published counts; Maryland's and Oregon's COVID-era rules beyond one web search for Maryland; Illinois's sawtooth sign.
- Montana's step deepening over time (16% to about 30%) is shown but not explained.
- Follow-up limits: the company matches in F3 are inferred from head-office locations and are not confirmed by any data; Illinois's opposite sawtooth sign; Alaska's permanent registration at 8 years; the Illinois testing area was matched by whole county; whether leased personal vehicles are what moved between owner types in the 2017 file.
- F6 limits: the state rules are from search summaries and fee amounts may be out of date; no data check was made at the other states' thresholds or for Alaska at age 8.
- F4 limits: the rental-fleet rules come from search summaries and were not confirmed as current law; no source ties any company's registrations to a state's rules; the effect of Maryland's July 2025 rental excise tax on the 2025 file was not looked at; Oklahoma's published rental registration counts were not compared with our organisation counts.

## Sources for the rules cited in the follow-up checks
- Montana MCA 61-3-562: https://archive.legmt.gov/bills/2022/mca/title_0610/chapter_0030/part_0050/section_0620/0610-0030-0050-0620.html
- Mississippi Code 27-19-47 (2019 edition): https://law.justia.com/codes/mississippi/2019/title-27/chapter-19/article-1/section-27-19-47/ ; text current as of January 2025: https://codes.findlaw.com/ms/title-27-taxation-and-finance/ms-code-sect-27-19-47/
- All-state rules (F6): one source link per row in `state_antique_permanent_registration_rules.csv`
- Kansas Department of Revenue, antique plates: https://ksrevenue.gov/dov-antique.html ; K.S.A. 8-166: https://law.justia.com/codes/kansas/chapter-8/article-1/section-8-166 ; Sedgwick County: https://sedgwickcounty.org/tag-office/permits-and-tags/antique-tags
- North Dakota DOT, vehicles more than 40 years old: https://www.dot.nd.gov/sites/www/files/documents/Motor%20Vehicle%20Services/vehicles-more-than-40-years-old-process.pdf ; NDCC 39-04-10.4: https://codes.findlaw.com/nd/title-39-motor-vehicles/nd-cent-code-sect-39-04-10-4/
- Missouri RSMo 301.147: https://revisor.mo.gov/main/OneSection.aspx?section=301.147 ; biennial registrations: https://dor.mo.gov/motor-vehicle/biennial-registrations.html ; RSMo 307.350: https://revisor.mo.gov/main/OneSection.aspx?section=307.350
- Oregon DMV fees: https://www.oregon.gov/odot/dmv/Pages/fees/vehicle.aspx ; handbook chapter M: https://www.oregon.gov/odot/DMV/docs/chapter_m.pdf
- Alaska DMV registration: https://dmv.alaska.gov/vehicle-services/general-vehicle-registration/ ; permanent registration: https://dmv.alaska.gov/vehicle-services/permanent-registration-for-trailers-and-older-vehicles/
- Indiana BMV emissions testing: https://www.in.gov/bmv/registration-plates/vehicle-emissions-testing-program
- Illinois 625 ILCS 5/3-414.5: https://ilga.gov/legislation/ilcs/documents/062500050K3-414.5.htm ; Illinois EPA emissions testing: https://epa.illinois.gov/topics/air-quality/mobile-sources/vehicle-emissions-testing.html
- Oklahoma 47 O.S. 1120.1: https://law.justia.com/codes/oklahoma/2021/title-47/section-47-1120-1/
- Hertz head-office move: https://newsroom.hertz.com/press-releases/press-release-details/hertz-announces-corporate-headquarters-relocation-worldwide-headquarters-move-for-increase/
- Fleet-leasing companies: https://www.automotive-fleet.com/articles/milestones-in-the-fleet-leasing-industry ; https://craft.co/ari-fleet/competitors ; https://www.cbinsights.com/company/enterprise-fleet-management-1

## Sources for the rental-fleet rules (F4)
- Oklahoma: 47 O.S. 1120.1 (link above); SB 1108 committee substitute, 2025–26: https://oklegislature.gov/cf_pdf/2025-26%20COMMITTEE%20SUBS/SCS/SB1108%20CS.PDF ; Service Oklahoma Form 722: https://Oklahoma.gov/content/dam/service-oklahoma/Documents/mv-forms/2023/722%20Affidavit%20for%20TitleRegistration%20of%20Rental%20Vehicles%20R01-2023.pdf ; Okla. Admin. Code 260:135-7-244: https://law.cornell.edu/regulations/oklahoma/OAC-260-135-7-244 ; 260:135-7-192: https://regulations.justia.com/states/oklahoma/title-260/chapter-135/subchapter-7/part-35/section-260-135-7-192 ; 710:95-4-3: https://www.law.cornell.edu/regulations/oklahoma/OAC-710-95-4-3 ; 68 O.S. 2110: https://law.justia.com/codes/oklahoma/title-68/section-68-2110/ ; annual vehicle registration report 2019: https://aem-prod.oklahoma.gov/content/dam/service-oklahoma/Documents/annual-vehicle-reg-report/MVAR-2019.pdf
- Missouri RSMo 301.032: https://www.revisor.mo.gov/main/OneSection.aspx?section=301.032 ; 12 CSR 10-23.550: https://law.cornell.edu/regulations/missouri/12-CSR-10-23-550
- Maryland MVA, rental fleet vehicle registration: https://mva.maryland.gov/your-mva-guide/businesses/commercial-vehicle-titles-registration/bulletins-fleets/rental-fleet-vehicle-registration ; excise tax on rental vehicles: https://mva.maryland.gov/your-mva-guide/businesses/bulletins-businesses/excise-tax-rental-vehicles ; 2025 Chapter 526 (HB 1464): https://mgaleg.maryland.gov/2025RS/chapters_noln/Ch_526_hb1464T.pdf ; 2021 committee testimony: https://mgaleg.maryland.gov/cmte_testimony/2021/wam/1YZ6DUxl1cPJfwISm8mM9NNTWddDEKqf1.pdf
- Virginia DMV, rental tax registration: https://www.dmv.virginia.gov/businesses/rental-tax/register ; Virginia Tax, motor vehicle rental tax and fee: https://tax.virginia.gov/motor-vehicle-rental-tax-and-fee
- Utah Code 41-1a-232: https://le.utah.gov/xcode/Title41/Chapter1A/C41-1a-S232_2025010120240501.pdf ; Idaho Code 49-402E: https://codes.findlaw.com/id/title-49-motor-vehicles/id-st-sect-49-402e/
- New Hampshire RSA 261:40-b: https://gc.nh.gov/rsa/html/XXI/261/261-40-b.htm ; New Jersey Admin. Code 13:18-2.17: https://regulations.justia.com/states/new-jersey/title-13/chapter-18/subchapter-2/section-13-18-2-17
- Kansas House tax committee testimony, March 2024: https://www.kslegislature.gov/li/b2023_24/committees/ctte_h_tax_1/documents/testimony/20240320_09.pdf ; Tennessee Code 55-4-123: https://codes.findlaw.com/tn/title-55-motor-and-other-vehicles/tn-code-sect-55-4-123/
- Florida Statutes Chapter 320: https://www.flsenate.gov/Laws/Statutes/2026/Chapter320
- Travel blog on out-of-state rental plates: https://yourmileagemayvary.com/2026/10/25/why-rental-cars-have-out-of-state-license-plates/
