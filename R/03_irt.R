# 03_irt.R
# Item calibration. Binary items, one factor, probit link, fitted by WLSMV on
# tetrachoric correlations. This is the normal-ogive IRT model:
#   1PL: equal loadings for all items;  2PL: free loadings.
# Conversion (factor variance 1, delta parameterisation):
#   a = lambda / sqrt(1 - lambda^2),  b = tau / lambda.
# "Don't know" and blank responses are scored incorrect, as in the test's
# own number-right score.

library(lavaan)

# Dimensionality check from the tetrachoric matrix.
tet <- psych::tetrachoric(X)$rho
ev <- eigen(tet, symmetric = TRUE, only.values = TRUE)$values
dim_tab <- data.frame(quantity = c("First eigenvalue", "Second eigenvalue",
                                   "Ratio first / second", "Share of variance, first"),
                      value = c(ev[1], ev[2], ev[1] / ev[2], ev[1] / 45))

m2pl <- paste("theta =~", paste(items, collapse = " + "))
m1pl <- paste("theta =~", paste(paste0("l*", items), collapse = " + "))
fit2 <- cfa(m2pl, data = dat, ordered = items, estimator = "WLSMV", std.lv = TRUE)
fit1 <- cfa(m1pl, data = dat, ordered = items, estimator = "WLSMV", std.lv = TRUE)

fm <- c("chisq.scaled", "df.scaled", "cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr")
fit_tab <- data.frame(model = c("1PL (equal discrimination)", "2PL"),
                      rbind(fitMeasures(fit1, fm), fitMeasures(fit2, fm)))
lrt <- lavTestLRT(fit2, fit1)
fit_tab$diff_chisq <- c(lrt[2, "Chisq diff"], NA)
fit_tab$diff_df <- c(lrt[2, "Df diff"], NA)
write.csv(fit_tab, file.path("outputs", "tables", "03_model_fit.csv"), row.names = FALSE)
write.csv(dim_tab, file.path("outputs", "tables", "03_dimensionality.csv"), row.names = FALSE)
print(dim_tab, digits = 3)
print(fit_tab, digits = 3)

lam <- lavInspect(fit2, "std")$lambda[items, "theta"]
tau <- lavInspect(fit2, "est")$tau[paste0(items, "|t1"), 1]
irt <- data.frame(item_info_tab[, c("item", "target_pair")],
                  loading = lam,
                  a_normal = lam / sqrt(1 - lam^2),
                  a_logistic = 1.702 * lam / sqrt(1 - lam^2),
                  b = tau / lam,
                  p_correct = colMeans(X))
irt <- irt[order(irt$b), ]
write.csv(irt, file.path("outputs", "tables", "03_2pl_parameters.csv"), row.names = FALSE)
print(head(irt, 5), digits = 3); print(tail(irt, 5), digits = 3)
irt <- irt[match(items, irt$item), ]

# Test information and conditional reliability under the 2PL.
theta_grid <- seq(-4, 4, by = 0.01)
# Item information a^2 phi(z)^2 / (Phi(z) (1 - Phi(z))), z = a (theta - b),
# computed on the log scale because Phi(z) (1 - Phi(z)) underflows for easy items.
item_info <- sapply(items, function(i) {
  a <- irt$a_normal[irt$item == i]
  z <- a * (theta_grid - irt$b[irt$item == i])
  a^2 * exp(2 * dnorm(z, log = TRUE) - pnorm(z, log.p = TRUE) -
              pnorm(z, lower.tail = FALSE, log.p = TRUE))
})
info <- rowSums(item_info)
cond_rel <- 1 - 1 / info
good <- theta_grid[cond_rel >= 0.80]
theta_hat <- as.numeric(lavPredict(fit2, method = "EBM"))
dat$theta <- theta_hat

info_tab <- data.frame(
  quantity = c("Peak test information", "Theta at peak",
               "Lowest theta with conditional reliability >= .80",
               "Highest theta with conditional reliability >= .80",
               "Share of test takers below that range",
               "Share of test takers above that range",
               "Items with b below 0 (easier than the average test taker)"),
  value = c(max(info), theta_grid[which.max(info)], min(good), max(good),
            mean(theta_hat < min(good)), mean(theta_hat > max(good)),
            sum(irt$b < 0))
)
write.csv(info_tab, file.path("outputs", "tables", "03_information_summary.csv"), row.names = FALSE)
print(info_tab, digits = 3)

p <- ggplot(data.frame(theta = theta_grid, info = info), aes(theta, info)) +
  geom_histogram(data = data.frame(theta = theta_hat),
                 aes(x = theta, y = after_stat(density) * max(info) / 0.5),
                 inherit.aes = FALSE, binwidth = 0.1, fill = "#d9e2ef", colour = NA) +
  geom_line(colour = "#1f4e8c", linewidth = 1) +
  geom_hline(yintercept = 5, linetype = "dashed", colour = "grey40") +
  annotate("text", x = -3.9, y = 5.6, label = "Information 5 (reliability .80)",
           hjust = 0, size = 3.2, colour = "grey30") +
  labs(x = expression("Vocabulary ability ("*theta*")"), y = "Test information",
       title = sprintf("The test is most precise below the average test taker (peak at theta = %.1f)",
                       theta_grid[which.max(info)]),
       subtitle = sprintf("Line: 2PL test information. Shaded: test takers' estimated ability. %.0f%% sit above the range where reliability is at least .80.",
                          100 * mean(theta_hat > max(good)))) +
  theme_minimal(base_size = 11) +
  theme(plot.title.position = "plot")
ggsave(file.path("outputs", "figures", "fig1_test_information.png"), p,
       width = 9, height = 5, dpi = 150, bg = "white")

# Item map: difficulty against discrimination.
p2 <- ggplot(irt, aes(b, a_logistic, label = sub("Q", "", item))) +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_point(colour = "#1f4e8c", size = 2) +
  geom_text(nudge_y = 0.09, size = 2.8, colour = "grey30") +
  labs(x = "Difficulty b (0 = average test taker)", y = "Discrimination a (logistic metric)",
       title = "Item map: most items are easy, and discrimination varies widely",
       subtitle = "Numbers are item numbers; see outputs/tables/03_2pl_parameters.csv for the words") +
  theme_minimal(base_size = 11) +
  theme(plot.title.position = "plot")
ggsave(file.path("outputs", "figures", "fig2_item_map.png"), p2,
       width = 8, height = 5.5, dpi = 150, bg = "white")
