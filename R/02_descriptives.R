# 02_descriptives.R
# Classical item statistics, reliability, score distribution, and a
# response-time check for rapid guessing.

library(psych)

X <- as.matrix(dat[, items])
rest_r <- sapply(items, function(i) cor(X[, i], dat$total - X[, i]))
ctt <- data.frame(
  item_info_tab[, c("item", "target_pair")],
  p_correct = colMeans(X),
  p_dont_know = colMeans(dontknow),
  item_rest_r = rest_r,
  median_seconds = apply(rt, 2, median, na.rm = TRUE)
)
write.csv(ctt, file.path("outputs", "tables", "02_item_statistics.csv"), row.names = FALSE)

kr20 <- psych::alpha(X, warnings = FALSE, check.keys = FALSE)$total$raw_alpha
score_summary <- data.frame(
  quantity = c("KR-20 reliability", "Mean number right", "SD number right",
               "Median number right", "Share scoring 43 or more of 45",
               "Easiest item p", "Hardest item p", "Lowest item-rest r"),
  value = c(kr20, mean(dat$total), sd(dat$total), median(dat$total),
            mean(dat$total >= 43), max(ctt$p_correct), min(ctt$p_correct), min(rest_r))
)
write.csv(score_summary, file.path("outputs", "tables", "02_score_summary.csv"), row.names = FALSE)
print(score_summary, digits = 3)

# Distractor analysis: among high scorers (40+ of 45), how many choose the
# key, and does any single wrong pair attract a sizeable share of them?
# A wrong pair that strong examinees favour suggests a second defensible answer.
decode <- function(code, w) {
  if (code == -1) return("don't know")
  if (code == 0) return("blank")
  paste(w[bitwAnd(code, 2^(0:4)) > 0], collapse = " / ")
}
high <- dat$total >= 40
distr <- do.call(rbind, lapply(seq_along(items), function(i) {
  w <- unlist(words[i, 2:6])
  codes <- ans[high, i]
  wrong <- codes[codes > 0 & codes != key[i]]
  top_wrong <- if (length(wrong)) names(sort(table(wrong), decreasing = TRUE))[1] else NA
  data.frame(item = items[i], target_pair = target_pair[i],
             high_scorers_choosing_key = mean(codes == key[i]),
             most_popular_wrong_pair = if (is.na(top_wrong)) NA else decode(as.numeric(top_wrong), w),
             high_scorers_choosing_it = if (is.na(top_wrong)) 0 else mean(codes == as.numeric(top_wrong)))
}))
distr$flag <- distr$high_scorers_choosing_it >= 0.10
write.csv(distr, file.path("outputs", "tables", "02_distractor_analysis.csv"), row.names = FALSE)
cat("High scorers (40+):", sum(high), "\n")
print(distr[distr$flag | distr$high_scorers_choosing_key < 0.8, ], digits = 3)

# Rapid-guessing check (Wise & Ma, 2012, normative threshold NT10):
# a response is "rapid" if faster than 10% of the item's median time
# (capped at 10 s). Rapid guesses should be near chance, 1 in 10 for
# picking a pair out of five words.
answered <- ans > 0
nt10 <- pmin(0.10 * apply(rt, 2, median, na.rm = TRUE), 10)
rapid <- sweep(rt, 2, nt10, "<") & answered
bands <- cut(rt, c(0, 1, 2, 3, 5, 10, 30, 600), right = FALSE)
acc_by_time <- aggregate(as.vector(resp[answered & !is.na(rt)]),
                         list(seconds = bands[answered & !is.na(rt)]),
                         function(x) c(n = length(x), accuracy = mean(x)))
acc_by_time <- data.frame(seconds = acc_by_time$seconds, acc_by_time$x)
rapid_tab <- data.frame(
  quantity = c("Answered responses flagged as rapid (NT10), %",
               "Accuracy of rapid responses", "Accuracy of other answered responses",
               "Test takers with any rapid response, %"),
  value = c(100 * mean(rapid[answered], na.rm = TRUE),
            mean(resp[rapid & !is.na(rapid)]),
            mean(resp[answered & !rapid & !is.na(rapid)]),
            100 * mean(rowSums(rapid, na.rm = TRUE) > 0))
)
write.csv(acc_by_time, file.path("outputs", "tables", "02_accuracy_by_response_time.csv"), row.names = FALSE)
write.csv(rapid_tab, file.path("outputs", "tables", "02_rapid_guessing.csv"), row.names = FALSE)
print(acc_by_time, digits = 3)
print(rapid_tab, digits = 3)
