# Pennsylvania Parole Data Project

My home state, Pennsylvania, gave more children life without parole than any other state in the country. I wanted to figure out how many people that really was, what has happened to them since, and why every source had a different number.

This project uses five public sources, 16 saved copies of the state parole board's page, and numbers from Michigan, all cleaned and tested in R.

![Line chart, December 2016 to March 2026. The total stays between 514 and 523. The number resentenced rises from 41 to 501. The number released rises from 10 to 323.](charts/timeline.png)

## Almost everyone got a new sentence, but a lot fewer got out

By March 31, 2026, 501 out of 523 people (96%) had been resentenced, but only 323 (62%) had been released. Releases have slowed down too, from about 29 a year in late 2019 through early 2021 to about 13 a year since mid-2022.

## The number kept changing because the state was fixing its own list

The totals in the five sources range from 514 to 523. Some of that is timing, but the footnotes on old copies of the state's page explain more of it:

- **523 to 521:** one person was listed twice, and another was taken off after a birth certificate check.
- **521 to 520:** a third person was just past his 18th birthday when the crime happened.
- **520 back to 523:** the page doesn't say why.

The state also counts people as "released" even if they died before they got out, so the 331 on its page is really 323.

## The parole board used to say yes to this group a lot more often than to everyone else

The state says this group gets approved 64% of the time. That's an average over almost ten years, and it looks completely different once you split it up.

![Chart of parole approval rates. Through 2019, 73% for people sentenced to life as children and 58% for everyone. In 2020 and after, 50% and 52%.](charts/parole_rate.png)

| | This group | Everyone | Difference (95% interval) | p-value |
|---|---|---|---|---|
| Through 2019 | 73.3% | 58.3% | +15.0 points (9.9 to 20.0) | < 0.001 |
| 2020 and after | 50.3% | 51.7% | -1.4 points (-8.4 to 5.5) | 0.69 |

Everyone's rate went down, but this group's dropped 16 points more (p < 0.001), and there's been no clear difference between them since 2020. This data can't say why. The strongest cases may have gone first, or the board may have gotten stricter.

## Pennsylvania let people out sooner than Michigan

![Line chart of the share released. Pennsylvania goes from 2% in December 2016 to 57% in March 2024. Michigan goes from 0% to 47%.](charts/michigan.png)

Michigan had the second-largest group, around 363 people. Pennsylvania has released a bigger share of its group, and it has stayed about 10 points ahead since 2017. One likely reason is that Michigan prosecutors [asked for life without parole again in 229 cases](https://www.michiganpublic.org/politics-government/2016-12-17/interactive-infographic-how-many-of-michigans-juvenile-lifers-have-been-resentenced), while Pennsylvania [did that in only a handful](https://digitalcommons.montclair.edu/cgi/viewcontent.cgi?article=1084&context=justice-studies-facpubs).

## What to keep in mind

- These are totals, so they can't say what happened to any one person or who is home today.
- The tests treat every parole decision as separate, but one person can have several. The main results still hold with half as many decisions.
- The years for "everyone" don't line up perfectly with the group's.
- Michigan's numbers come from news stories and state reports, so they're less exact.

## Running it

Open `run_all.R` in RStudio, set the working directory to this folder, and install `dplyr`, `readr`, `tidyr` and `ggplot2`. Every number is in `data/` with its link, date and notes. A blank cell means the source didn't say.

**Sources:** [PublicSource](https://www.publicsource.org/most-of-pennsylvanias-juvenile-lifers-are-still-awaiting-their-new-day-in-court/), [Associated Press](https://www.cbsnews.com/pittsburgh/news/pennsylvania-grapples-new-sentences-juvenile-lifers/), [Howard Center](https://cnsmaryland.org/interactives/fall-2019/behind-bars/pennsylvania.html), [Pennsylvania Parole Board](https://www.pa.gov/agencies/parole/resources/statistics), [Prison Policy Initiative](https://www.prisonpolicy.org/reports/parole_appendix2_grantrates.html), [House Appropriations Committee](https://www.pahouse.com/files/Documents/Appropriations/series/3007/Prob_Parole_BP_120417.pdf). Michigan links are in `data/michigan_counts.csv`.
