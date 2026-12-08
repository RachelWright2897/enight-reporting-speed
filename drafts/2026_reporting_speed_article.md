# Fast Counts, Slower Calls: Election Night Reporting in 2026

*Draft, December 3, 2026. Every number below comes from AP call times (figures 10 and 11) and the timestamped state results files (figure 3a and the new early-count figure in this folder). See "Method and caveats" before quoting anything.*

Most states counted quickly on November 3. Four hours after polls closed, the typical Senate or governor race had 93% of its final vote reported. Twelve hours after, it had 99%. AP called nearly every statewide race overnight: 33 of 35 Senate races and 34 of 36 governor races within 12 hours. Still, calls came later than in 2024, and early returns often painted a picture that the rest of the count undid. In the first hour, that picture was usually more Democratic than the final result.

## Senate races were called a little faster than governor races

| AP calls, 2026 | U.S. Senate (35) | Governor (36) |
|---|---:|---:|
| Called at poll close | 10 | 9 |
| Within 1 hour | 12 (34%) | 10 (28%) |
| Within 4 hours | 28 (80%) | 24 (67%) |
| Within 12 hours | 33 (94%) | 34 (94%) |
| Median hours after poll close | 2.6 | 2.9 |
| Called more than a day later | MS (Nov. 11), AK (Nov. 17) | KS (Nov. 12), AK (Nov. 14) |

The gap is concentrated in the overnight window. Ten governor races were called between four and 12 hours after polls closed, compared with five Senate races. These include New Hampshire, South Carolina, Vermont, Alabama, Michigan, Arizona, Oregon and Nevada, all called after midnight Eastern.

Twenty-six states had both contests on the ballot. In those states the two races sit on the same ballot and come in on the same count, so a gap in call times reflects the race, not the count. The governor race was called later in 12 of these states, the Senate race in 8, and the two within five minutes of each other in 6. Where the governor call lagged, the governor race was usually closer. In Georgia, the Democratic governor candidate won by 8.7 points and the Senate race was called at 55 minutes against 144. In New Mexico, the governor margin was 14.7 points against 26.5, and the calls came at 101 minutes against 1. Across the 49 races we can match to state files, call time tracks the final margin (Spearman ρ = −0.31, p = .03) but not how fast the state counted (ρ = 0.16, p = .27). How close a race is decides when AP calls it. How fast the state counts matters much less.

**Kansas is the outlier worth explaining.** AP called the Senate race (D +12.9) 3.4 hours after polls closed. It did not call the governor race (D +9.3 in the same count) until November 12. Nothing in the reporting pace explains a nine-day gap, so this needs a look at what AP was waiting on.

**Calls were slower than in 2024.** In 2024 the median Senate and governor races were both called one hour after polls closed. In 2026 the medians were 2.6 and 2.9 hours. House calls held steady at about 2.2 hours median in both years. By 12 hours the 2026 Senate class was further along than 2024's (94% called against 83%). The 2024 governor comparison rests on only 11 mostly safe races, so we would not read much into it. *(Figure 11.)*

**Closeness drove the calls even harder in 2024.** Using AP's final 2024 counts, call time tracks the gap between the top two candidates much more tightly than it did in 2026. Across 46 Senate and governor races, ρ = −0.71 (p < .001), and among the 35 Senate races alone, ρ = −0.78. The 12 races decided by less than 10 points were called a median 6.4 hours after polls closed, against 15 minutes for the other 34. Five of the six slowest calls were Senate races decided by under 2.5 points: Arizona (147 hours), Nevada (74), Pennsylvania (44), Michigan (19) and Wisconsin (17). Maine, the sixth, is the exception: Angus King won by 17 points but wasn't called for 38 hours, likely because of the state's ranked-choice rules. House calls show the same pattern (ρ = −0.63 across 409 races). The 11 governor races were mostly safe and show no clear relationship (ρ = −0.24, p = .47). We can't test 2024's counting speed the same way: the lab's 2024 results files have statewide running counts only for Georgia and North Carolina, three races in all.

## Did slower-reporting states see more lead changes? Not clearly. The answer depends on whose clock you trust.

We count a lead change each time the leader in the running statewide count switched, once 5% of the vote was in. Thirteen of 51 statewide races had at least one (18 in all). Senate and governor races in the same state share a count, so the fair unit is the state. Each state is placed by when its slower race reached 90% of its final vote, timed from poll close. Colorado is left out because its state files are frozen (see caveats), which leaves 30 states:

| Hours after poll close to 90% reported | State files: states | With a lead change | AP count: states | With a lead change |
|---|---:|---|---:|---|
| 4 or less | 15 | 3 (AR, IA, SC) | 18 | 4 (AR, FL, IA, SC) |
| 4 to 12 | 8 | 2 (ID, NE) | 7 | 2 (ID, VA) |
| More than 12 | 7 | 3 (AK, FL, VA) | 5 | 2 (AK, NE) |

Timed by the state files, the slowest states were the likeliest to see the lead flip: 3 of 7, against 3 of 15 among the fastest (state-level ρ = 0.38, p = .04). Timed by AP's count, the relationship mostly disappears (ρ = 0.14, p = .46). The difference comes down to a few states. Florida's and Virginia's files took days to reach 90%, but AP's count got there in 1.2 and 4.5 hours, and Nebraska moves the other way. Since Florida's files are already suspect (see caveats), we'd lean on the AP timing: there's no clear link between slow counting and lead changes. Two other findings point the same way:

- **Big swings don't track speed.** Races that reached 90% within 12 hours averaged 6.6 snapshot-to-snapshot moves of more than a point. Slower races averaged 6.8. Pennsylvania had the most big moves (22) and no lead change.
- **Fast states flip because of what they count first.** Arkansas reached 90% in under three hours, yet its Senate count went from D +11.8 at 5% reported to R +11.8 final. Iowa's Senate race went from D +12.7 to R +6.2. In both, early returns leaned on ballots that favored Democrats, and the election-day vote reversed them within the night. Idaho and Nebraska's Senate races, independent-versus-Republican contests, followed the same pattern.

The slow tier also carries the most data caveats (see below), so the table above is a first cut, not a finding to headline.

## Early returns overstated Democrats, but only for the first few hours

One hour after polls closed, 39 two-party races had results in the files. In 24 of them, the running count was more than a point more Democratic than the final two-party share. In 7 it was more than a point more Republican, and 8 were within a point. The median race's Republican share was 3.7 points below where it finished, roughly a 7.5-point overstatement of the Democratic margin. Measured at the moment each race reached 5% reported, 38 of 48 two-party races had a more Democratic margin than the final, by a median of 7.7 points. Senate and governor races looked alike: 12 of 20 Senate races and 12 of 19 governor races ran more Democratic at the one-hour mark.

The largest early overstatements came in Kansas, where the Republican share was 18 points below final with 30% counted, Pennsylvania's governor race (14 points, 18% counted), Arkansas (12 points, 25%) and Iowa's Senate race (10 points, 10%). The early count ran the other way in New Jersey's Senate race (7.4 points more Republican, 64% counted), Virginia (6.5, 16%), Louisiana, Wisconsin, Rhode Island and California.

**By four hours the early lean had mostly washed out.** Of 44 races with results at four hours, 29 were within a point of final, with a median gap of about 0.2 points. What remained ran slightly toward Democrats. Nine races still had a more Republican count than they would finish with: Michigan's two races (about 3.4 points each), Virginia (3.4), Alaska (about 2.5), California (2.0), New Jersey (1.8) and Texas (1.2–1.5). Six races still ran more Democratic, led by Nebraska's governor race (2.1), Arizona (2.0), Kentucky (1.8) and Florida (1.7). The pattern is a fast "red shift" over the first few hours as election-day precincts report, then a small, late "blue shift" in the states that count mail last. *(New figure: `drafts/2026_early_count_shift.png`.)*

## Other takeaways

- **About half the races were mostly counted within four hours.** In AP's count, 35 of 71 Senate and governor races reached 90% of their final vote within four hours of polls closing: 20 of 35 Senate races and 15 of 36 governor races. None got there within the first hour. Florida was fastest, at 1.2 hours. *(Figure 17.)* In the state results files the four-hour mark looks about the same: 27 of 51 races were at 90% or more (figure 3a).
- **A handful of states account for nearly all of the waiting.** In AP's count, Alaska (240 hours, as ranked-choice tabulation waited on late mail), California's governor race (166), Maryland's (117) and Arizona's (50) took more than two days to reach 90%, and Colorado and Oregon took just under two days (44 and 45 hours). Mississippi's Senate race (called Nov. 11) and Kansas's governor race were the only other calls that slipped past the first night.
- **Early leads are a poor guide, and how they mislead depends on the order a state counts in.** States that report mail first show an early Democratic lean, and states that report it last show a late one. Coverage that labels returns by ballot type would tell viewers more than coverage that labels them by share reported.

## Method and caveats

- **Sources.** AP call times for all 35 Senate and 36 governor races (figure 10). The 2024 comparison uses AP's 2024 JSON (figure 11). Its margins are top-two margins from AP's final 2024 counts (`drafts/data/ap2024_call_time_margin.csv`), while the 2026 margins come from the state files, so the two years' correlations use different sources and samples (46 races against 49). Reporting speed, lead changes and early-count distance come from the timestamped state results files (`R/compare.R`), covering 51 Senate and governor races in 31 states. The race-level tables behind this draft are in `drafts/data/`.
- **Clocks.** Call times, benchmarks and figure 17 are measured from each state's earliest poll close (Eastern). The state files' clock starts at their first file, so a late scrape makes a state look slow. Minnesota's first file came 5.2 hours after its polls closed and already held nearly the whole count, while AP had Minnesota at 90% after 3.7 hours. The lead-change table (`drafts/data/lead_change_tiers.R`, `lead_change_tiers.csv`) gives both clocks.
- **Colorado's state files are unusable for speed.** Every Colorado file from election night to Dec. 2 holds the same roughly 3,000 votes per statewide race, against AP's final 2.7 million. That's why figure 3a shows Colorado at 100% by four hours. Drop Colorado from the state-file speed and lead-change numbers, or re-scrape it.
- **Early-count distance** is the running two-party Republican share minus its final value. It is limited to D–R contests, which leaves out the Idaho, Nebraska and South Dakota Senate races.
- **Check before publishing.** (1) **Colorado's** files show a negative D–R margin in races Democrats won, so Colorado is left out of the direction analysis until the sign is confirmed. (2) **Florida's** files don't reach 90% of their final total until about 10 days out, though AP called both races within about two hours. That looks like a late addition to the files' totals rather than slow counting, and Florida's two lead changes need a check against the AP count. (3) **West Virginia's** files reach 50% only 140 hours out, which suggests the scrape missed election night. Both Florida and West Virginia fall in the state files' slow tier, and AP's count puts both under 2.5 hours. That's why the lead-change relationship holds on the state-file clock and fades on AP's. (4) Figure 3a was drawn in an earlier run. Its values match the tables in `drafts/data/`.
- **Figure.** `drafts/2026_early_count_shift.png` is drawn with ggmedsl (`drafts/2026_early_count_shift.R`). If it goes into the paper, it should become a numbered script in `code/`.
