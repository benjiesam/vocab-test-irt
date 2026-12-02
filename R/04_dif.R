# 04_dif.R
# Differential item functioning (DIF) between native and non-native English
# speakers, and between men and women, by two standard methods:
#   * Mantel-Haenszel with the ETS A/B/C classification (Holland & Thayer, 1988)
#   * Logistic regression with Nagelkerke R-squared effect sizes
#     (Swaminathan & Rogers, 1990; Jodoin & Gierl, 2001)
# Both condition on total score, purified in a second stage by removing
# category C items from the matching score.

mh_item <- function(y, g, match) {
  # g: TRUE = focal group. Strata are matching-score levels with both groups present.
  tab <- table(match, g, y)
  storage.mode(tab) <- "double"   # integer counts overflow in nR * nF * m1 * m0
  num <- den <- a_sum <- e_sum <- v_sum <- 0
  P <- Q <- R <- S <- RS <- PS_QR <- 0
  for (k in dimnames(tab)$match) {
    A <- tab[k, "FALSE", "1"]; B <- tab[k, "FALSE", "0"]
    C <- tab[k, "TRUE", "1"];  D <- tab[k, "TRUE", "0"]
    nR <- A + B; nF <- C + D; N <- nR + nF
    if (nR == 0 || nF == 0 || N < 2) next
    num <- num + A * D / N
    den <- den + B * C / N
    m1 <- A + C; m0 <- B + D
    a_sum <- a_sum + A
    e_sum <- e_sum + nR * m1 / N
    v_sum <- v_sum + nR * nF * m1 * m0 / (N^2 * (N - 1))
    # Robins, Breslow & Greenland (1986) variance of log alpha
    Pk <- (A + D) / N; Qk <- (B + C) / N; Rk <- A * D / N; Sk <- B * C / N
    P <- P + Pk * Rk; Q <- Q + Qk * Sk; PS_QR <- PS_QR + Pk * Sk + Qk * Rk
    R <- R + Rk; S <- S + Sk
  }
  alpha <- num / den
  var_log <- P / (2 * R^2) + PS_QR / (2 * R * S) + Q / (2 * S^2)
  delta <- -2.35 * log(alpha)            # ETS delta; positive favours the focal group
  se_delta <- 2.35 * sqrt(var_log)
  chi <- (abs(a_sum - e_sum) - 0.5)^2 / v_sum
  p <- pchisq(chi, 1, lower.tail = FALSE)
  # ETS categories
  cls <- if (abs(delta) >= 1.5 && (abs(delta) - 1) / se_delta > 1.645) "C"
         else if (abs(delta) >= 1 && p < 0.05) "B" else "A"
  c(alpha = alpha, delta = delta, se_delta = se_delta, chisq = chi, p = p, class = cls)
}

nagelkerke <- function(fit, n) {
  y <- fit$y
  ll <- as.numeric(logLik(fit))
  ll0 <- sum(dbinom(y, 1, mean(y), log = TRUE))   # intercept-only model
  (1 - exp(2 * (ll0 - ll) / n)) / (1 - exp(2 * ll0 / n))
}

lr_item <- function(y, g, match) {
  d <- data.frame(y = y, g = g, m = match)
  f0 <- glm(y ~ m, binomial, d)
  f1 <- glm(y ~ m + g, binomial, d)
  f2 <- glm(y ~ m * g, binomial, d)
  r0 <- nagelkerke(f0, nrow(d)); r1 <- nagelkerke(f1, nrow(d)); r2 <- nagelkerke(f2, nrow(d))
  p_unif <- anova(f0, f1, test = "Chisq")[2, "Pr(>Chi)"]
  p_total <- anova(f0, f2, test = "Chisq")[2, "Pr(>Chi)"]
  dR2 <- r2 - r0
  size <- if (p_total >= 0.05 || dR2 < 0.035) "negligible" else if (dR2 < 0.070) "moderate" else "large"
  c(dR2_uniform = r1 - r0, dR2_total = dR2, p_uniform = p_unif, p_total = p_total, lr_size = size)
}

run_dif <- function(group, focal) {
  keep <- !is.na(dat[[group]])
  Y <- X[keep, ]
  g <- dat[[group]][keep] == focal
  # Stage 1: total score as matching variable.
  s1 <- t(sapply(items, function(i) mh_item(Y[, i], g, rowSums(Y))))
  flagged <- items[s1[, "class"] == "C"]
  # Stage 2: purified matching score (C items removed, studied item kept).
  out <- lapply(items, function(i) {
    anchor <- setdiff(items, setdiff(flagged, i))
    m <- rowSums(Y[, anchor, drop = FALSE])
    c(mh_item(Y[, i], g, m), lr_item(Y[, i], g, m))
  })
  res <- data.frame(item = items, do.call(rbind, out), stringsAsFactors = FALSE)
  num <- c("alpha", "delta", "se_delta", "chisq", "p", "dR2_uniform", "dR2_total", "p_uniform", "p_total")
  res[num] <- lapply(res[num], as.numeric)
  res$stage1_class <- s1[, "class"]
  res$grouping <- group
  res$focal <- focal
  res$favours <- ifelse(res$delta > 0, focal, "reference")
  merge(item_info_tab[, c("item", "target_pair", "all_words")], res, by = "item", sort = FALSE)
}

dif_native <- run_dif("native", "non-native")
dif_gender <- run_dif("gender", "female")
dif_native$favours[dif_native$favours == "reference"] <- "native"
dif_gender$favours[dif_gender$favours == "reference"] <- "male"
write.csv(dif_native, file.path("outputs", "tables", "04_dif_native_language.csv"), row.names = FALSE)
write.csv(dif_gender, file.path("outputs", "tables", "04_dif_gender.csv"), row.names = FALSE)

summ <- function(d) data.frame(
  grouping = d$grouping[1],
  ets_A = sum(d$class == "A"), ets_B = sum(d$class == "B"), ets_C = sum(d$class == "C"),
  C_favouring_focal = sum(d$class == "C" & d$delta > 0),
  C_favouring_reference = sum(d$class == "C" & d$delta < 0),
  lr_moderate_or_large = sum(d$lr_size != "negligible"),
  agreement_C_vs_lr = mean((d$class == "C") == (d$lr_size != "negligible")))
dif_summary <- rbind(summ(dif_native), summ(dif_gender))
write.csv(dif_summary, file.path("outputs", "tables", "04_dif_summary.csv"), row.names = FALSE)
print(dif_summary)
show <- dif_native[dif_native$class != "A", c("item", "target_pair", "delta", "class", "dR2_total", "lr_size", "favours")]
print(show[order(show$delta), ], digits = 3)
showg <- dif_gender[dif_gender$class != "A", c("item", "target_pair", "delta", "class", "dR2_total", "lr_size", "favours")]
print(showg[order(showg$delta), ], digits = 3)

# Cognate check. If the items that favour non-native speakers do so because
# their words have Latin roots, they should favour speakers of Romance
# languages more than speakers of Germanic languages. Country is used as a
# proxy for first language (the data have no first-language variable), and
# mixed-language countries (Belgium, Switzerland, Canada) are left out.
romance  <- c("FR", "ES", "IT", "PT", "BR", "MX", "AR", "CO", "CL", "PE", "RO", "VE", "EC", "UY")
germanic <- c("DE", "NL", "SE", "NO", "DK", "AT", "IS")
nn <- which(dat$native == "non-native")
lang_grp <- rep(NA_character_, nrow(dat))
lang_grp[dat$native == "native"] <- "native"
lang_grp[intersect(nn, which(raw$country %in% romance))]  <- "romance"
lang_grp[intersect(nn, which(raw$country %in% germanic))] <- "germanic"
c_items <- dif_native$item[dif_native$class == "C"]
anchor_all <- setdiff(items, c_items)
sub_delta <- function(focal_label) {
  keep <- lang_grp %in% c("native", focal_label)
  Y <- X[keep, ]; g <- lang_grp[keep] == focal_label
  t(sapply(items, function(i) {
    m <- rowSums(Y[, union(anchor_all, i), drop = FALSE])
    as.numeric(mh_item(Y[, i], g, m)[c("delta", "se_delta")])
  }))
}
dr <- sub_delta("romance"); dg <- sub_delta("germanic")
cog <- data.frame(item = items, target_pair = item_info_tab$target_pair,
                  full_delta = dif_native$delta, full_class = dif_native$class,
                  delta_romance = dr[, 1], se_romance = dr[, 2],
                  delta_germanic = dg[, 1], se_germanic = dg[, 2])
cog$romance_minus_germanic <- cog$delta_romance - cog$delta_germanic
write.csv(cog, file.path("outputs", "tables", "04_cognate_check.csv"), row.names = FALSE)
fav_nn  <- cog$full_class == "C" & cog$full_delta > 0
fav_nat <- cog$full_class == "C" & cog$full_delta < 0
cog_summary <- data.frame(
  item_set = c("C items favouring non-native speakers", "C items favouring native speakers", "All other items"),
  n_items = c(sum(fav_nn), sum(fav_nat), sum(!fav_nn & !fav_nat)),
  mean_delta_romance = c(mean(cog$delta_romance[fav_nn]), mean(cog$delta_romance[fav_nat]),
                         mean(cog$delta_romance[!fav_nn & !fav_nat])),
  mean_delta_germanic = c(mean(cog$delta_germanic[fav_nn]), mean(cog$delta_germanic[fav_nat]),
                          mean(cog$delta_germanic[!fav_nn & !fav_nat])),
  items_where_romance_gt_germanic = c(sum(cog$romance_minus_germanic[fav_nn] > 0),
                                     sum(cog$romance_minus_germanic[fav_nat] > 0),
                                     sum(cog$romance_minus_germanic[!fav_nn & !fav_nat] > 0)),
  n_romance = sum(lang_grp == "romance", na.rm = TRUE),
  n_germanic = sum(lang_grp == "germanic", na.rm = TRUE)
)
cog_summary$mean_difference <- cog_summary$mean_delta_romance - cog_summary$mean_delta_germanic
write.csv(cog_summary, file.path("outputs", "tables", "04_cognate_summary.csv"), row.names = FALSE)
print(cog[fav_nn | fav_nat, c("item", "target_pair", "full_delta", "delta_romance", "delta_germanic")], digits = 3)
print(cog_summary, digits = 3)

# Figure: MH delta by item for native language, labelled where B or C.
fd <- dif_native
fd$lab <- ifelse(fd$class != "A", paste0(fd$item, " ", fd$target_pair), "")
fd$item <- factor(fd$item, levels = fd$item[order(fd$delta)])
p <- ggplot(fd, aes(delta, item, colour = class)) +
  annotate("rect", xmin = -1, xmax = 1, ymin = -Inf, ymax = Inf, fill = "grey94") +
  geom_vline(xintercept = c(-1.5, 1.5), linetype = "dashed", colour = "grey60") +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_point(size = 2.2) +
  geom_text(aes(label = lab), hjust = ifelse(fd$delta > 0, -0.08, 1.08), size = 2.8,
            show.legend = FALSE) +
  scale_colour_manual(values = c(A = "#9aa5b1", B = "#d08a2e", C = "#b33a3a"),
                      name = "ETS class") +
  scale_x_continuous(expand = expansion(mult = 0.45)) +
  labs(x = "Mantel-Haenszel delta (positive = easier for non-native speakers of equal ability)",
       y = NULL,
       title = "Which words behave differently for non-native English speakers?",
       subtitle = "Grey band: negligible (|delta| < 1). Dashed lines: the ETS threshold for large DIF (|delta| = 1.5).") +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(size = 6.5), plot.title.position = "plot",
        legend.position = "top")
ggsave(file.path("outputs", "figures", "fig3_dif_native_language.png"), p,
       width = 9, height = 8.5, dpi = 150, bg = "white")
