# 01_clean.R
# Score the 45 vocabulary items from the raw answer codes, check the scoring
# against the totals in the source file, and build grouping variables.

raw <- read.delim(file.path("data", "raw", "VIQT_data.csv.gz"), stringsAsFactors = FALSE)

items <- paste0("Q", 1:45)

# Answer key from the codebook. Each answer is the integer value of a 5-bit
# pattern marking which two of the five words were chosen.
key <- c(24, 3, 10, 5, 9, 9, 17, 10, 17, 10, 5, 17, 9, 5, 18, 18, 3, 12, 18, 18,
         3, 18, 6, 12, 17, 10, 10, 9, 9, 3, 6, 10, 17, 3, 17, 24, 17, 5, 5, 24,
         5, 5, 12, 10, 9)
names(key) <- items

# The five words in each question, and the two that are synonyms.
words <- read.table(text = "
Q1 tiny faded new large big
Q2 shovel spade needle oak club
Q3 walk rob juggle steal discover
Q4 finish embellish cap squeak talk
Q5 recall flex efface remember divest
Q6 implore fancy recant beg answer
Q7 deal claim plea recoup sale
Q8 mindful negligent neurotic lax delectable
Q9 quash evade enumerate assist defeat
Q10 entrapment partner fool companion mirror
Q11 junk squeeze trash punch crack
Q12 trivial crude presidential flow minor
Q13 prattle siren couch chatter good
Q14 above slow over pierce what
Q15 assail designate arcane capitulate specify
Q16 succeed drop squeal spit fall
Q17 fly soar drink peer hop
Q18 disburse perplex muster convene feign
Q19 cistern crimp bastion leeway pleat
Q20 solder beguile distant reveal seduce
Q21 dowager matron spank fiend sire
Q22 worldly solo inverted drunk alone
Q23 protracted standard normal florid unbalanced
Q24 admissible barbaric lackluster drab spiffy
Q25 related intrinsic alien steadfast pertinent
Q26 facile annoying clicker obnoxious counter
Q27 capricious incipient galling nascent chromatic
Q28 noted subsidiary culinary illustrious begrudge
Q29 breach harmony vehement rupture acquiesce
Q30 influence power cauterize bizarre regular
Q31 silence rage anger victory love
Q32 sector mean light harsh predator
Q33 house carnival yeast economy domicile
Q34 depression despondency forswear hysteria integrity
Q35 memorandum catalogue bourgeois trigger note
Q36 fulminant doohickey ligature epistle letter
Q37 titanic equestrian niggardly promiscuous gargantuan
Q38 stanchion strumpet pole pale forstall
Q39 yearn reject hanker despair indolence
Q40 introduce terminate shatter bifurcate fork
Q41 omen opulence harbinger mystic demand
Q42 hightail report abscond perturb surmise
Q43 fugacious vapid fractious querulous extemporaneous
Q44 cardinal pilot full trial inkling
Q45 fixed rotund stagnant permanent shifty", stringsAsFactors = FALSE)
# Bit 1 (value 1) is the first word, bit 5 (value 16) the fifth.
target_pair <- sapply(seq_along(items), function(i) {
  w <- unlist(words[i, 2:6])
  paste(w[bitwAnd(key[i], 2^(0:4)) > 0], collapse = " / ")
})
item_info_tab <- data.frame(item = items, key = key, target_pair = target_pair,
                            all_words = apply(words[, 2:6], 1, paste, collapse = " "))

ans <- as.matrix(raw[, items])
resp <- (ans == matrix(key, nrow(ans), 45, byrow = TRUE)) * 1L   # 1 correct, 0 otherwise
dontknow <- (ans == -1) * 1L
skipped  <- (ans == 0) * 1L

# Scoring check: our number-right and number-wrong must equal the source totals.
stopifnot(all(rowSums(resp) == raw$score_right),
          all(rowSums(ans > 0 & resp == 0) == raw$score_wrong))

dat <- data.frame(id = seq_len(nrow(raw)), resp, check.names = FALSE)
dat$total    <- rowSums(resp)
dat$n_dk     <- rowSums(dontknow)
dat$n_wrong  <- raw$score_wrong
dat$native <- factor(ifelse(raw$engnat == 1, "native", ifelse(raw$engnat == 2, "non-native", NA)),
                     levels = c("native", "non-native"))
dat$gender <- factor(ifelse(raw$gender == 1, "male", ifelse(raw$gender == 2, "female", NA)),
                     levels = c("male", "female"))
dat$age <- ifelse(raw$age >= 13 & raw$age <= 90, raw$age, NA)
dat$education <- ifelse(raw$education %in% 1:4, raw$education, NA)

# Response times (ms) per item; non-positive values and values over 10 minutes are errors.
rt <- as.matrix(raw[, paste0("E", 1:45)]) / 1000
rt[rt <= 0 | rt > 600] <- NA

sample_flow <- data.frame(
  quantity = c("Test takers in file (all completed the follow-up survey)",
               "Native English speakers", "Non-native English speakers",
               "Language status missing",
               "Male", "Female", "Gender other or missing",
               "Item responses coded 'don't know' (%)", "Item responses left blank (%)",
               "Response times discarded as impossible (%)"),
  value = c(nrow(dat), sum(dat$native == "native", na.rm = TRUE),
            sum(dat$native == "non-native", na.rm = TRUE), sum(is.na(dat$native)),
            sum(dat$gender == "male", na.rm = TRUE), sum(dat$gender == "female", na.rm = TRUE),
            sum(is.na(dat$gender)),
            100 * mean(dontknow), 100 * mean(skipped), 100 * mean(is.na(rt)))
)
write.csv(sample_flow, file.path("outputs", "tables", "01_sample.csv"), row.names = FALSE)
print(sample_flow, digits = 3)
