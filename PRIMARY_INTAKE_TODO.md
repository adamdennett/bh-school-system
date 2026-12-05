# TODO: from primary demand to primary intake, 2016 to 2026 and beyond

Written 2026-12-04. To pick up, open a session in this repo and say:
"Do `PRIMARY_INTAKE_TODO.md`". Delete this file when it is done.

## Progress (5 December 2026)

Done: steps 1 to 5 below, in `R/33_primary_intake.R` and
`primary_intake.qmd` ("From preferences to places"). Children by year,
the allocation simulation, the retrospective run (offers R² 0.93), the
closures and the admission number cuts. The decay is now set by the
allocation at 0.16 per walking minute, which supersedes the 0.020 from
preference totals; `primary.qmd` and `primary_summary.qmd` say so, and the
maps use the new decay. A named ranking of modelled fill is in
`data-raw/private/` (gitignored), not published.

Forecasting done too (`R/34_primary_forecast.R`, "Can it forecast?" on
`primary_intake.qmd`): with attractiveness held, the model does not beat
carrying each school's offers forward, a year or three ahead, even where
something changed. City applicants are projected from births to 2029
(about 1,880 to 1,910 a year; surplus about 500 places). A named
projection is in `data-raw/private/`.

Still to do:

- **Better school-level forecasts**, if wanted: let attractiveness carry
  each school's recent trend (for example last year's balanced value),
  and test again against the naive forecast.
- **Centre and suburbs.** A decay that differs by area.
- **Church schools' own criteria**, where the schools publish them.
- **A primary tab in the simulator**, once the forecast test holds up.

## The aim

Turn the primary preference model (`R/30` to `R/32`, `primary.qmd`,
`primary_summary.qmd`) into a model of **intake**: who is offered a place
where, and so how full each school is. This is the step the secondary
simulator takes with its capacity ceiling and the council's priorities.

Then run it **back in time, year by year from 2016**, with the schools,
places and children of each year, to see whether it recreates what
happened, and use it to ask two questions:

1. **Closures.** Did the schools that closed look, in the model, like the
   ones that should have? Were others in the same position?
2. **The warning signs.** What do the recent cuts in admission numbers and
   site closures say about which schools are under pressure, and are the
   cuts in the places the model would put them?

## What the city has done, 2016 to 2026 (from the factsheets)

**Schools that closed:**

- St Peter's Community Primary: last intake 2023, closed August 2024.
- St Bartholomew's CE Primary: last intake 2023, closed December 2024.
- St Joseph's Catholic Primary: last intake 2024, closed August 2025.
- Middle Street Primary: closed August 2026, after 2 offers for 30
  places in its last round.

**Admission number cuts:**

| School | Year | From | To |
|---|---|---|---|
| Brackenbury | 2017 | 60 | 30 |
| Coombe Road | 2019 | 60 | 30 |
| Moulsecoomb | 2019, 2022 | 90 | 60, then 30 |
| West Hove Infant | 2019, 2021 | 240 | 210, then 180 |
| Westdene | 2020 | 90 | 60 |
| Hangleton | 2021 | 90 | 60 |
| Mile Oak | 2021 | 90 | 60 |
| Balfour | 2022 | 120 | 90 |
| Benfield | 2022 | 60 | 30 |
| West Blatchington | 2022 | 60 | 30 |
| Hertford | 2023 | 60 | 30 |
| Brunswick | 2024 | 120 | 90 |
| Downs Infant | 2024 | 120 | 90 |
| Saltdean | 2025 | 90 | 60 |
| Stanford Infant | 2025 | 90 | 60 |
| Woodingdean | 2026 | 60 | 30 |

Check Rudyard Kipling (the factsheets give 45 plus 15 added for Woodingdean
families in 2026; the panel shows 60, 30, 60) and the 2025 to 2026 West
Hove sites.

**Site changes and re-registrations:** Hertford (infant and junior became
one primary, with a site closure; check the date and which site), Benfield,
Hangleton, Moulsecoomb and Woodingdean (new URNs on the same sites). Use
GIAS open and close dates and `reason_closed`.

**The city as a whole:** 3,060 places and 2,686 offers in 2016; 2,430 and
1,979 in 2026. Places fell by 630 and offers by about 700, so surplus places
grew even as places were cut. 2026 fill is lowest at Middle Street (7%),
Benfield, Queens Park and St Mary Magdalen (30%).

## The work

### 1. An allocation layer

Model the 2026/27 primary arrangements, as the secondary model does for
secondary:

- **Preferences.** Each family names up to three schools (four from 2026).
  Generate ranked preferences from the model's choice probabilities
  (sequential choice without replacement), so second and third preferences
  are modelled as well as first.
- **Community schools.** The council's priorities: looked-after children,
  exceptional need, siblings (use the published sibling offers), then
  distance, straight-line, nearest first, up to the admission number.
  Equal preference, so the best-ranked school that can offer a place wins.
- **Church and other own-admission schools.** Their own criteria are not
  published in a usable form. Start with faith-plus-distance and say so.
- **Children refused everywhere** go to the nearest school with space, as
  the council allocates them.
- **Reuse the secondary simulator's allocation code** (`app/R/model.R`,
  `run_sim()` and the priorities tiers) wherever it fits, rather than a new
  engine.

### 2. Children by year, not just Census 2021

The model's children are Census 2021 0 to 4 year-olds for every year. For
a retrospective run each year needs its own four-year-olds:

- ONS small-area population estimates by single year of age (LSOA, mid
  2015 to the latest), aged 4 in the year of entry, spread to Output Areas
  by their Census 2021 share.
- Check the city totals against the factsheets' preference counts and the
  council's published Reception cohort figures.
- Forward years: births and the council's school-place planning (SCAP)
  projections, as the secondary model does.

### 3. Calibrate and validate against what is published

- **Offers per school per year**, 2016 to 2026: already in the panel
  (`offers` and offers by preference).
- **Furthest distance offered**, 116 school-years: now a test of the
  allocation, not just the preferences.
- **Offers by preference rank**: the share of families offered their first
  preference, from the factsheets.
- **Offer day and September differ.** The factsheets are March offers.
  If September Reception rolls are used (DfE school census, school level),
  compare them as separate quantities and always say which is which.

### 4. The retrospective run, 2016 to 2026

For each year, with that year's open schools, admission numbers and
children: modelled preferences, offers and fill for every school, against
the published figures. Report fit by school and year, and where it fails.

### 5. Closures and admission number cuts

- **Before each closure**, how full did the model expect the school to be,
  and how did it rank among all the city's schools on modelled fill and on
  the trend in modelled demand?
- **Counterfactuals.** Rerun each year with each closed school kept open:
  where would its children have gone, how much further would they travel
  (especially from deprived neighbourhoods, as the secondary model measures
  deprived children's extra journey), and how many surplus places would
  the city have carried?
- **Admission number cuts.** Did the cuts land where modelled surplus was
  greatest? Rerun with the cuts reversed, and with the same total cut spread
  differently.
- **Site closures.** Hertford and the others: the same counterfactual.
- **Ask Adam before naming** any school the model rates as at risk that has
  not already been named publicly (Brunswick and Coldean have been, for
  intake cuts). The private table can go in `data-raw/private/` (gitignored).

### 6. Outputs

- A new section on `primary.qmd` and the overview page: the retrospective
  fit, the closure and cut questions, and maps of modelled fill by school
  over time (an animation or year slider would show it best).
- Only once it reproduces the past reasonably: a primary tab in the
  simulator.

## Things to keep in mind

- **Decay.** The preference decay is 0.020 per walking minute (0.019 to
  0.023), fitted to school totals and furthest distances. The one-decay
  model is too wide at central schools and too narrow at wide-draw ones, so
  try a centre and suburb split before relying on school-level fill.
- **No split by disadvantage** is published for primary preferences or
  offers. Where deprived-neighbourhood journeys are reported, say they come
  from where children live, not from published group figures.
- **Published data only**, and no hint of pupil-level records in anything
  public.
- **Inputs:** `data/primary_inputs.rds` (R/30), `data/primary_model.rds`
  (R/31), `data/primary_flows.rds` (R/32), and the furthest distances in
  `data-raw/primary_furthest_offer.csv`.
