### Is an Uncertain Prospect Less Preferred Than Its Worst Possible Outcome? New Evidence on the Uncertainty Effect

In a seminal article in the Quarterly Journal of Economics, Gneezy, List, and Wu report the discovery of the uncertainty effect. In a series of experiments, the authors find that people are averse to picking the uncertain option even when the certain choice is worse than the worst possible outcome of the uncertain option. In both surveys, people chose cash more often when the alternative was a lottery than when it was the fixed gift card. On Lucid, fewer chose cash when we made the minimum prize explicit. On Prolific, the gap was small when we described the lottery using natural frequencies. The pattern reversed in a bonus choice that also changed the stakes and wording.

<img src="figs/lucid_exp.png" alt="Lucid Exp. Results" width="350">
<img src="figs/prolific_exp1.png" alt="Prolific Exp. 1 Results" width="350">
<img src="figs/prolific_exp2.png" alt="Prolific Results (Bonus)" width="350">


### Data

* [Lucid](data/lucid/)
* [Prolific](data/prolific)

### Scripts

From the repository root, run the [scripts](scripts/) in one R session with tidyverse, knitr, xtable and lme4 installed.

```sh
Rscript --vanilla -e 'source("scripts/01_lucid.R"); source("scripts/02_prolific.R")'
```

The first Prolific figure uses the question tagged in the export for each person. All 796 people in the April 30 sample answered all four questions. The script also reports the within-person difference in cash choices (10.4 percentage points, paired SE 1.6). The export does not establish question order. The bonus figure uses 795 recorded choices. The historical bonus lists do not establish delivery.

The older Stata exploration uses a separate numeric export and is outside this build. To rebuild the paper, run `cd ms && latexmk -pdf -jobname=uncertainty main.tex`.

### Manuscripts

* [Manuscript](ms/)

### Authors

Doug Ahler and Gaurav Sood
