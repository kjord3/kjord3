# Bracket model v2

Predicts the NCAA men's tournament field and seeds from each team's Selection Sunday résumé. Scored like the Bracket Matrix (Paymon score: 3 points per team picked, 3 more for an exact seed, 1 for a seed one line off; 408 is perfect).

```
Rscript bracket_model_v2.R                          # backtest 2008-2026
Rscript bracket_model_v2.R predict sheet_2027.csv   # predict a season (76-team field by default; add 68 for the old format)
HALF=5 Rscript bracket_model_v2.R                  # optional: weight recent seasons more (half-life in seasons)
```
Packages: dplyr, readr, glmnet.

## Results

Walk-forward: each season is predicted by a model trained only on earlier seasons.

| Season | Teams | Exact seed | Off by 1 | Paymon | Matrix consensus | Average bracketologist |
|---|---|---|---|---|---|---|
| 2021 | 66 | 38 | 20 | 332 | – | – |
| 2022 | 67 | 49 | 13 | 361 | 370 | 347 |
| 2023 | 65 | 36 | 23 | 326 | 379 | 357 |
| 2024 | 66 | 35 | 25 | 328 | 342 | 339 |
| 2025 | 66 | 52 | 12 | 366 | 366 | 355 |
| 2026 | 67 | 46 | 20 | 359 | 388 | 371 |

2021-26 totals: 397/408 teams, 64.5% exact seeds, 92.9% within one line, 345.3 Paymon a year (2016-19: 328.5).

v1 (`matrix_challenge.R`) scored 363 on 2025 but was only ever tested on that one season. With its bugs fixed and each season tested by a model trained on the other 2021-25 seasons, its features and models average about 327: 319, 312, 314, 322 and 366.

## What changed from v1

1. **Data: 18 seasons, not 5.** `resumes_2008_2026.csv` has every Division I team from 2008-2026 as of Selection Sunday: NET (RPI before 2019), KenPom, BPI, Torvik rank, KPI and SOR (2021-25, from `matrix.csv`), AP rank the week before, W-L, conference record, Q1A/Q1/Q2/Q3/Q4 records, an estimated wins above bubble, seed, the committee's overall seed (2012-26), conference champion and eligibility. With only 2021-25 to learn from, the model overfits. This change is the biggest gain.
2. **Conference champions fixed** in `matrix.csv`:
   - 2022 Jacksonville St. got the ASUN bid (Bellarmine was ineligible).
   - 2023 Fairleigh Dickinson got the NEC bid (Merrimack was ineligible).
   - 2025 UC San Diego won the Big West, not San Diego St.
3. **Banned teams can't be picked:** 2021 Arizona and Auburn, 2022 Oklahoma St., and others.
4. **At-large model trains on non-champions only.** v1 counted every champion as an at-large "Yes".
5. **Both steps are ranking models.** Each learns, within a season, which of two teams the committee put ahead. That matches the problem (a fixed number of slots) better than a yes/no or ordinal model. The seed step learns from the committee's full 1-68 seed list, not just the 16 lines.
6. **Training and prediction match:**
   - v1's `BPI_` had `+ NET` in training but not in prediction.
   - `scale()` used different samples in training and prediction.
   - The coefficients were typed in by hand. They now come from the fit.
   - `BPI_` divided by `KPI_cwg`, which can be near zero. It is gone.
7. **Blank Q1/Q4 values handled.** `matrix.csv` leaves them blank for about half the teams. v1 quietly dropped those rows, so those teams could never be picked.
8. **First Four / Opening Round** pairs the last at-large teams and the lowest champions, as the committee does. It works for 65-, 68- and 76-team fields; 2027 has 76 teams and 44 at-large bids.
9. **Paymon is computed from the data.** v1 had the counts typed in and gave 2 points per exact seed.

## TIER and big-game results

`resumes_2008_2026.csv` has TIER as of Selection Sunday for every team: the TIER core fit on games through Selection Sunday, with the previous season as prior. It also has big-game columns:
- **NET-based:** top-10 and top-25 wins, and the best win on the quadrant location scale.
- **TIER-based:** TIER's WAB, quality wins (wins weighted by how hard they would be for a bubble team), bad losses, best win and wins over TIER's top 25.

Each set was tested with a rule fixed beforehand: add it only if 2008-19 gains at least 1 Paymon point a year with no teams lost, then confirm on 2021-26 (leave-one-season-out).

| Added to the model | 2008-19 Paymon/yr | 2021-26 Paymon/yr | Kept? |
|---|---|---|---|
| nothing (team-sheet inputs) | 322.0 | 343.3 | – |
| TIER rank | 323.2 | 345.2 | **yes** |
| big games, NET | 322.7 | 343.0 | no |
| big games, TIER | 321.1 | 346.7 | no: helps recent seasons, hurts 2008-19 |
| TIER rank + big games, TIER | 320.6 | 347.7 | no |

TIER rank is in the model. On the walk-forward backtest it gains 2.7 a year on 2016-19 and is flat on 2021-26 (345.3 vs 345.8). The big-game columns stay in the file for anyone who wants to test them further. TIER's big-game numbers do help 2021-26, which could mean the committee now weighs big wins more, but four seasons can't settle that.

## What drives the predictions

Getting in: wins above bubble matters most, then Q1 and Q2 wins, then conference record. Fifteen or more losses is penalized hard. Seeding: wins above bubble, the AP poll from the week before, NET, the predictive ratings and Q1A wins.

Things that did not help in testing:
- **Official KPI and SOR for 2021-25.** Adding them made 2021-25 slightly worse (342 vs 347 a year).
- **A Torvik-style predictive rating** added on top of the others.
- **Schedule strength and conference strength** on their own: NET, WAB and the quadrants already carry them.
- **Conference-tournament wins and last-10 record.**

## The gap to the Bracket Matrix

I compared the model team by team with the Matrix consensus for 2022, 2024, 2025 and 2026. The Matrix is ahead by about 52 points over those four seasons: 12, 5, 10 and 25.

| Where the points go | Points |
|---|---|
| Seeding, lines 1-4 | about 22 |
| Seeding, champions on lines 13-16 (almost all 2026) | about 15 |
| Seeding, at-large teams on lines 9-12 | about 8 |
| Which teams get in | about 6 |

What I tested to close it:

| Change | Result | Kept? |
|---|---|---|
| Committee's February top-16 preview (`top16_preview_2017_2026.csv`) | +0.3 to +0.8 a year; the Selection Sunday résumé already contains it | no |
| Extra weight on power-conference tournament champions | no consistent miss to fix | no |
| Weighting recent seasons more (`HALF` setting) | helps 2021-26 by 2.4, hurts 2016-19 by 2.5 in this model | option only (default off) |
| Real Selection Sunday data for 2026 | given week-old data like 2026's, the model loses 4 points in 2025 and 12 in 2024 | needs the data (see below) |

Most of the remaining gap is the order of nearly equal teams at the seed-line borders. The model misses the committee's seed list by about 2 spots per team on average.

**What would help most now:** a `torvik26.csv` (the team sheet as of Selection Sunday 2026, the file `top25.r` reads). With it, 2026 gets real Selection Sunday numbers instead of week-old ones.

## Missing-information study

For each kind of information the model might be missing, I built features and ran the full model forward in time: each season predicted only from earlier seasons, using the Python version of the model with recent seasons weighted more. The pass rule was fixed before any results: at least +1.0 Paymon a year on 2012-19 with no fewer teams picked, then confirmed on 2021-26.

| Information | Features | 2012-19 vs baseline | 2021-26 vs baseline | Verdict |
|---|---|---|---|---|
| Baseline | – | 330.3 / yr | 349.3 / yr | – |
| Head-to-head | net head-to-head wins, entered pair by pair | -1.3 | -1.0 | fail |
| Player availability | share of minutes of regulars out for the last 2 games, recent absences, top player out | -0.8 | -2.8 | fail |
| Recent absences only | – | -2.0 | -2.5 | fail |
| Availability, seeding step only | – | -0.8 | -1.3 | fail |
| Sunday championship games | won / lost on Selection Sunday | -0.6 | -2.8 | fail |
| Non-conference schedule | non-conference SOS | +1.0 (+1 team) | -0.3 | passes 2012-19, not confirmed: not kept |
| Road record | road + neutral wins, road win % | -0.1 | -2.3 | fail |
| Program pedigree | appearances in last 5, last seed, best seed in 3 | -3.1 | -0.8 | fail |
| Preseason expectations | preseason AP rank | -0.3 | +0.5 | fail |
| Nonlinear seeding | boosted trees on team pairs | -0.5 | -1.3 | fail |
| Linear + boosted average | – | -0.5 | 0.0 | fail |
| Committee top-16 preview (tested earlier, leave-one-season-out) | February reveal rank | about +0.5 (2017-19) | about +0.5 | fail |

What this says:
- **Availability:** the committee does not consistently adjust for injuries. The availability columns do catch real cases (Cooper Flagg 2025, Caleb Wilson and JT Toppin 2026), but those teams were not marked down in a consistent way.
- **Head-to-head:** the committee does weigh it (the fitted weight is positive), but only about 1 in 8 pairs of tournament teams met, and it did not improve predictions.
- **Reputation:** pedigree and preseason expectations add nothing beyond the current AP poll.

With the information that can be gathered for past seasons, the model is at its limit. The remaining gap to the Matrix is the order of near-equal teams, plus information bracketologists have that isn't recorded anywhere I can reach: the committee's thinking as reported during the season, and timely injury news.

`resumes_2008_2026.csv` now also has `Miss_Share`, `Miss_Share_Recent`, `Top_Player_Out` and `Players_Out` (from hoopR box scores, as of Selection Sunday) for further tests.

## Known gaps

- **The Matrix is still about 20 points a year ahead in 2022-26.** Most of the gap is in 2023 and 2026. Bracketologists see things a team sheet doesn't show: injuries (West Virginia 2025), the committee's February top-16 preview and Sunday contingency moves (Purdue 2026).
- **2026's Selection Sunday NET is estimated** from the March 9 NET plus that week's ratings changes. That hurts the 2026 low seeds.
- **The WAB column is an estimate from game results.** For a new season, use Torvik's WAB from the team sheet.

## Predicting a new season

Make a CSV with the columns of `resumes_2008_2026.csv` for every team, and leave `Seed` and `Overall_Seed` empty. Most values come from the Torvik/NCAA team sheet on Selection Sunday, plus the W-L, conference record and AP poll. `Champ` = 1 for conference champions; `Ineligible` = 1 for banned or transitioning teams.

Data sources:
- Kaggle March Machine Learning Mania 2026 (games, seeds, conference tournaments, Massey ordinals)
- Wikipedia (committee seed lists)
- The Bracket Matrix (consensus scores)
- `matrix.csv` (Torvik team-sheet values)
