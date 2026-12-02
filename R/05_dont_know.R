# 05_dont_know.R
# The test penalised wrong answers (-0.35) and offered a "don't know" option.
# Formula scoring like this has long been suspected of disadvantaging people
# who are less willing to guess (Ben-Shakhar & Sinai, 1991; Baldiga, 2014).
# Question: at the same vocabulary ability, who chooses "don't know" more often?
#
# Ability here must not be computed from the don't-know responses themselves,
# or the comparison is circular. So the 2PL is refitted with don't-know and
# blank responses treated as missing, and ability is estimated from answered
# items only.

Xa <- X
Xa[ans <= 0] <- NA
d_ans <- data.frame(Xa)
fit_ans <- cfa(m2pl, data = d_ans, ordered = items, estimator = "WLSMV",
               std.lv = TRUE, missing = "pairwise")
# lavPredict() returns NA for anyone with a missing response, so ability is
# scored here by EAP (standard normal prior, 81-point grid) from the
# answered items only, using the 2PL parameters of fit_ans.
lam_a <- lavInspect(fit_ans, "std")$lambda[items, "theta"]
tau_a <- lavInspect(fit_ans, "est")$tau[paste0(items, "|t1"), 1]
a_a <- lam_a / sqrt(1 - lam_a^2); b_a <- setNames(as.numeric(tau_a) / lam_a, items)
grid <- seq(-4, 4, length.out = 81)
logP <- sapply(items, function(i) pnorm(a_a[i] * (grid - b_a[i]), log.p = TRUE))                     # 81 x 45
logQ <- sapply(items, function(i) pnorm(a_a[i] * (grid - b_a[i]), lower.tail = FALSE, log.p = TRUE))
Xa1 <- Xa; Xa1[is.na(Xa1)] <- 0
Xa0 <- 1 - Xa; Xa0[is.na(Xa0)] <- 0
loglik <- Xa1 %*% t(logP) + Xa0 %*% t(logQ)                                                             # n x 81
logpost <- sweep(loglik, 2, dnorm(grid, log = TRUE), "+")
w <- exp(logpost - apply(logpost, 1, max))
dat$theta_answered <- as.numeric((w %*% grid) / rowSums(w))
stopifnot(!anyNA(dat$theta_answered))

# People who answered no item at all have no information on ability
# (EAP would just return the prior mean), so they are left out.
dat$n_answered <- rowSums(ans > 0)
d5 <- dat[!is.na(dat$gender) & !is.na(dat$native) & !is.na(dat$age) & dat$n_answered > 0, ]
cat("Test takers who answered no items (excluded):", sum(dat$n_answered == 0), "\n")
cat("Analysis sample for the don't-know model:", nrow(d5), "\n")
d5$age_grp <- cut(d5$age, c(12, 24, 39, 90), labels = c("13-24", "25-39", "40+"))
m_dk <- glm(cbind(n_dk, 45 - n_dk) ~ theta_answered + gender + native + age_grp,
            family = quasibinomial, data = d5)
co <- summary(m_dk)$coefficients
dk_tab <- data.frame(term = rownames(co), estimate_logit = co[, 1], se = co[, 2],
                     odds_ratio = exp(co[, 1]),
                     or_lower = exp(co[, 1] - 1.96 * co[, 2]),
                     or_upper = exp(co[, 1] + 1.96 * co[, 2]), row.names = NULL)
write.csv(dk_tab, file.path("outputs", "tables", "05_dont_know_model.csv"), row.names = FALSE)
print(dk_tab, digits = 3)

raw_rates <- aggregate(cbind(dk_rate = n_dk / 45, wrong_rate = n_wrong / 45, number_right = total) ~ gender,
                       data = d5, FUN = mean)
raw_rates$theta_answered <- tapply(d5$theta_answered, d5$gender, mean)[as.character(raw_rates$gender)]
write.csv(raw_rates, file.path("outputs", "tables", "05_rates_by_gender.csv"), row.names = FALSE)
print(raw_rates, digits = 3)

# How much is a don't-know worth? Among answered responses, accuracy by
# ability band. A guess has positive expected value under the -0.35 penalty
# whenever P(correct) > 0.35 / 1.35 = 0.26.
d5$band <- cut(d5$theta_answered, quantile(d5$theta_answered, 0:5 / 5), include.lowest = TRUE,
               labels = paste0("Q", 1:5, c(" (lowest)", "", "", "", " (highest)")))
idx <- match(d5$id, dat$id)
acc_ans <- sapply(levels(d5$band), function(b) {
  rows <- idx[d5$band == b]
  mean(resp[rows, ][ans[rows, ] > 0])
})
band_tab <- data.frame(ability_quintile = levels(d5$band),
                       accuracy_when_answering = acc_ans,
                       dont_know_rate_male = tapply(d5$n_dk[d5$gender == "male"] / 45, d5$band[d5$gender == "male"], mean),
                       dont_know_rate_female = tapply(d5$n_dk[d5$gender == "female"] / 45, d5$band[d5$gender == "female"], mean))
write.csv(band_tab, file.path("outputs", "tables", "05_by_ability_quintile.csv"), row.names = FALSE)
print(band_tab, digits = 3)

# Figure: don't-know rate against ability, by gender.
d5$theta_bin <- cut(d5$theta_answered, seq(-4, 4, by = 0.25))
fig <- aggregate(cbind(dk = n_dk / 45) ~ theta_bin + gender, d5, mean)
fig$n <- aggregate(n_dk ~ theta_bin + gender, d5, length)$n_dk
fig <- fig[fig$n >= 30, ]
fig$mid <- sapply(as.character(fig$theta_bin), function(s)
  mean(as.numeric(strsplit(gsub("[](]", "", s), ",")[[1]])))
p <- ggplot(fig, aes(mid, dk, colour = gender)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.8) +
  scale_colour_manual(values = c(male = "#1f4e8c", female = "#c46b2a"), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%")) +
  labs(x = expression("Vocabulary ability from answered items ("*theta*")"),
       y = "Share of items answered 'don't know'",
       title = "At the same ability, women choose 'don't know' more often than men",
       subtitle = "Bins of width 0.25 with at least 30 people per gender") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", plot.title.position = "plot")
ggsave(file.path("outputs", "figures", "fig4_dont_know_by_gender.png"), p,
       width = 8, height = 5, dpi = 150, bg = "white")
