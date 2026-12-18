# Item response analysis of an online vocabulary test

Each of the 45 questions on this test shows five words, and the test taker picks the two that mean the same thing. Wrong answers cost 0.35 points, and there is a "don't know" option. This project asks the questions a testing programme would ask before trusting the scores:

1. How well do the items fit an item response model, and where on the ability scale does the test measure precisely?
2. Do any items work differently for native and non-native English speakers, or for men and women, of the same ability (differential item functioning, DIF)?
3. Does the "don't know" option treat groups differently?

The data are 12,173 test takers from the Open Psychometrics Vocabulary IQ Test. All analysis is in R and is reproduced by one script.

## Main findings

**1. The scoring and the data check out.** My scoring of the raw answer codes reproduces the dataset's own number-right and number-wrong totals for every test taker. Rapid guessing, a common problem in low-stakes online tests, is almost absent. Only 0.015% of answered responses were faster than the usual rapid-guessing threshold (10% of the item's median time; Wise & Ma, 2012). Fast answers were generally the accurate ones: answers given in 3 to 5 seconds were 96% correct, against 71% for answers that took 30 seconds or more.

**2. A two-parameter model is needed, but it still fits only moderately.** The items differ a great deal in how well they discriminate, so the one-parameter model, which assumes equal discrimination, fits clearly worse (scaled chi-square difference 6,962 on 44 df). Under the two-parameter model (2PL), discrimination on the logistic metric ranges from 0.30 (Q7, deal / sale) to 3.63 (Q24, lackluster / drab).

| Model | CFI | RMSEA | SRMR |
|---|---|---|---|
| 1PL (equal discrimination) | .867 | .056 | .166 |
| 2PL | .903 | .049 | .105 |

The 2PL's CFI of .903 and SRMR of .105 are mediocre. The first eigenvalue of the tetrachoric matrix is 4.8 times the second (22.2 against 4.6). That supports treating the test as measuring one dominant ability, but it leaves room for a secondary dimension. Part of that secondary dimension could be the word-origin effect in finding 4. I report the fit as it is rather than treat the model as settled.

**3. The test is too easy for this sample.** 37 of the 45 items are easier than the average test taker (b < 0). Test information peaks at θ = −0.93, almost one standard deviation below the average. Conditional reliability is at least .80 from θ = −3.56 to 1.34, but 6.9% of test takers sit above that range. KR-20 reliability is .93 overall. That high figure hides the fact that the strongest test takers are measured imprecisely, because their scores pile up near the maximum.

![Test information](outputs/figures/fig1_test_information.png)

**4. Item analysis finds one item that is probably flawed.** Among the 3,321 test takers who scored 40 or more, only 57% chose the keyed answer to Q7 (deal / sale). Another 19% chose claim / recoup and 13% chose claim / plea, and claim and plea are arguably synonyms themselves. Q7 also has the lowest discrimination on the test. In an operational programme, this item would go back to its writers. Q4 and Q25 each have one wrong pair that draws just over 10% of strong test takers, which is worth a second look.

![Item map](outputs/figures/fig2_item_map.png)

**5. Word origin drives DIF between native and non-native speakers.** Matching on total score, Mantel–Haenszel analysis puts 14 of the 45 items in ETS category C, the category for large DIF. Seven favour each group, so the effects roughly cancel in the total score, but they don't cancel for any individual test taker.

* Items easier for non-native speakers: incipient / nascent, partner / companion, house / domicile, epistle / letter, solo / alone, bifurcate / fork, memorandum / note. Most of these pairs contain a word with a Latin root.
* Items easier for native speakers: fly / soar, lackluster / drab, yearn / hanker, crimp / pleat, depression / despondency, hightail / abscond, shovel / spade. Most of these are everyday or colloquial English. The largest effect is fly / soar: 98% of native speakers get it right, against 72% of non-native speakers, and 15% of non-native speakers answer "don't know".

![DIF by native language](outputs/figures/fig3_dif_native_language.png)

**6. Splitting non-native speakers by language family partly supports the cognate explanation.** The data have no first-language variable, so I used country as a proxy. I compared 407 non-native speakers from countries where a Romance language is spoken with 399 from countries where a Germanic language is spoken, leaving out mixed-language countries. All seven items that favour non-native speakers favour the Romance group more: mean delta 4.2 against 2.3, and house / domicile alone is 7.4 against 3.2. The clearest single item is shovel / spade (German *Spaten*). It slightly favours Germanic speakers (+1.7) and strongly disadvantages Romance speakers (−4.4).

But the Romance group also shows larger DIF on the items that favour native speakers (−5.3 against −3.4). So part of the pattern is simply that the Romance group's DIF is larger in both directions, perhaps because that group differs more from native speakers overall. The evidence is consistent with cognates helping, but this design cannot isolate that effect. A dataset that records first language would.

**7. The two DIF methods disagree about how much DIF there is.** Logistic regression with the Jodoin and Gierl (2001) effect-size thresholds calls only three items moderate or large: fly / soar, lackluster / drab and incipient / nascent. Those thresholds are known to be conservative. The ETS classification makes more of the same pattern. I report both, because which method a programme uses changes which items it would review.

**8. Gender DIF is smaller and more mixed.** Five items are category C by Mantel–Haenszel, and none passes the logistic regression thresholds. Four of the five favour women: dowager / matron, depression / despondency, crimp / pleat and prattle / chatter. The other, titanic / gargantuan, favours men. Familiarity with the domain a word comes from, as with crimp / pleat and sewing, is the usual explanation offered for patterns like these. These data cannot test it.

**9. At equal ability, women and non-native speakers choose "don't know" more often.** Ability here is estimated from answered items only. Otherwise the comparison would be circular, since choosing "don't know" lowers the number-right score. Holding that ability constant in a quasi-binomial model:

| Predictor | Odds ratio for answering "don't know" (95% CI) |
|---|---|
| Ability, per SD | 0.69 (0.67 to 0.71) |
| Women vs men | 1.17 (1.12 to 1.22) |
| Non-native vs native | 2.05 (1.96 to 2.15) |
| Age 25 to 39 vs 13 to 24 | 0.65 (0.62 to 0.68) |
| Age 40+ vs 13 to 24 | 0.45 (0.43 to 0.48) |

![Don't know by gender](outputs/figures/fig4_dont_know_by_gender.png)

This matches earlier research on penalised scoring (Ben-Shakhar & Sinai, 1991; Baldiga, 2014). Whether it costs anyone points is a separate question. With a 0.35 penalty, guessing pays whenever the chance of being right is above 26%. Even the lowest ability quintile was right on 65% of the items it chose to answer. But those were items people chose to answer, which they presumably knew better than the ones they skipped. These data cannot show how they would have done on the skipped items, so I do not claim a score penalty, only a difference in behaviour.

## Data

The data come from the Vocabulary IQ Test run by Open Psychometrics (July 2017 to March 2018), distributed on Kaggle as [Vocabulary IQ Test Responses](https://www.kaggle.com/datasets/lucasgreenwell/vocabulary-iq-test-responses) under the Open Database License (ODbL 1.0). The raw data file is included in `data/raw/` gzip-compressed (`VIQT_data.csv.gz`, so it fits GitHub's browser upload limit) but otherwise unchanged, with the codebook. R reads the compressed file directly. The dataset includes only people who also completed an optional follow-up survey, so it is a self-selected group of volunteers, mostly from English-speaking countries.

| | n |
|---|---|
| Test takers | 12,173 |
| Native English speakers | 9,368 |
| Non-native English speakers | 2,739 |
| Men / women | 5,536 / 6,111 |

13.3% of item responses were "don't know" and 0.9% were left blank. Both are scored as incorrect for the item response models, matching the test's own number-right score. Response times of zero or less, or over 10 minutes, are treated as recording errors (0.9% of times).

## Methods

* **Item response models** (`R/03_irt.R`): one-factor models for binary items with a probit link, fitted by WLSMV on tetrachoric correlations in lavaan. This is the normal-ogive IRT model, with a = λ / √(1 − λ²) and b = τ / λ. I fitted it this way instead of with `mirt`, which was not available in my build environment. `mirt` would fit the same model by full-information maximum likelihood, and it would also allow a three-parameter model with a guessing parameter, which this project does not fit. Test information is computed on the log scale to avoid numerical underflow for the easiest items.
* **DIF** (`R/04_dif.R`): Mantel–Haenszel with the Robins–Breslow–Greenland variance and the ETS A/B/C rules (Holland & Thayer, 1988), plus logistic regression with Nagelkerke R² (Swaminathan & Rogers, 1990; Jodoin & Gierl, 2001). Both use two-stage purification. Category C items from the first pass are removed from the matching score, except the item being studied. Both methods are written out in the script rather than called from a package, so every step can be checked.
* **"Don't know" analysis** (`R/05_dont_know.R`): the 2PL is refitted with "don't know" and blank responses treated as missing, and ability is scored by EAP from answered items only. The 43 people who answered no item at all are excluded, because their score would just be the prior mean.

## Reproducing

```r
install.packages(c("lavaan", "psych", "ggplot2"))
```

```
Rscript run_all.R
```

The full run takes a few minutes. Built and tested with R 4.3.3 and lavaan 0.6.17. `outputs/sessionInfo.txt` records the exact environment. The script reports two warnings, both expected: the tetrachoric matrix needs smoothing to be positive definite, and lavaan notes the 43 test takers with no answered items.

```
run_all.R                 runs everything in order and tallies warnings
R/01_clean.R              scoring, check against source totals, groups
R/02_descriptives.R       item statistics, KR-20, distractor analysis, rapid guessing
R/03_irt.R                dimensionality, 1PL vs 2PL, parameters, test information
R/04_dif.R                Mantel-Haenszel and logistic DIF, cognate check
R/05_dont_know.R          who chooses "don't know" at equal ability
outputs/tables/           every number quoted above, as CSV
outputs/figures/          the four figures
```

## References

Baldiga, K. (2014). Gender differences in willingness to guess. *Management Science, 60*(2), 434–448.

Ben-Shakhar, G., & Sinai, Y. (1991). Gender differences in multiple-choice tests: The role of differential guessing tendencies. *Journal of Educational Measurement, 28*(1), 23–35.

Holland, P. W., & Thayer, D. T. (1988). Differential item performance and the Mantel–Haenszel procedure. In H. Wainer & H. I. Braun (Eds.), *Test validity* (pp. 129–145). Lawrence Erlbaum.

Jodoin, M. G., & Gierl, M. J. (2001). Evaluating Type I error and power rates using an effect size measure with the logistic regression procedure for DIF detection. *Applied Measurement in Education, 14*(4), 329–349.

Swaminathan, H., & Rogers, H. J. (1990). Detecting differential item functioning using logistic regression procedures. *Journal of Educational Measurement, 27*(4), 361–370.

Wise, S. L., & Ma, L. (2012). Setting response time thresholds for a CAT item pool: The normative threshold method. Paper presented at the annual meeting of the National Council on Measurement in Education, Vancouver.

## Licence

Code: MIT (see `LICENSE`). Data: Open Database License (ODbL 1.0), from Open Psychometrics via Kaggle; the raw files in `data/raw/` are redistributed unchanged under that licence.

## AI use

I used AI coding tools (Claude, by Anthropic) to write much of the R code and this README, and I checked each result against the data myself.
