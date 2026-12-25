############################################################################################
# Bracket model v2 -- who makes the NCAA field on Selection Sunday and where they are seeded.
# Scored like the Bracket Matrix (Paymon score): 3 per team picked, +3 for an exact seed, +1 for one line off.
#
# What changed from matrix_challenge.R (v1):
#  * Data: 18 seasons (2008-2026, resumes_2008_2026.csv) instead of 2021-2025. More seasons is the biggest gain.
#  * Conference champions fixed (2022 Jacksonville St., 2023 Fairleigh Dickinson, 2025 UC San Diego);
#    postseason-banned teams (2021 Arizona and Auburn, 2022 Oklahoma St., ...) can't be picked.
#  * At-large model trains on non-champions only (v1 counted champions as at-large "Yes").
#  * Both steps are ranking models: within a season, which of two teams the committee put ahead.
#    This fits the problem (a fixed number of slots) better than a yes/no or ordinal model.
#  * The seed model learns from the committee's 1-68 seed list (2012-26), not just the 16 seed lines.
#  * Same feature formulas and scaling in training and prediction (v1: BPI_ had "+ NET" only in training,
#    and scale() used different samples). Coefficients come from the fit, not typed in.
#  * First Four / Opening Round handled like the committee; works for 65, 68 and 76-team fields.
#  * Every season is tested with a model trained without it; Paymon is computed, not hard-coded.
# New features: TIER rank at Selection Sunday (passed a pre-set test: +1.2 Paymon/yr on 2008-19, +1.9 on 2021-26),
#   quadrant 1A wins, Q2 record, Q3+Q4 losses, wins above bubble, W-L and conference record,
#   15+ loss and losing-conference flags, AP rank the week before Selection Sunday, within-season ranks.
#
# Usage:  Rscript bracket_model_v2.R                          # backtest 2008-2026
#         Rscript bracket_model_v2.R predict sheet.csv [76]   # predict a new season (same columns, Seed empty)
############################################################################################
suppressPackageStartupMessages({library(dplyr); library(readr); library(glmnet)})
args <- commandArgs(trailingOnly = TRUE)
hist_path <- "resumes_2008_2026.csv"
HALF <- as.numeric(Sys.getenv("HALF", "Inf"))  # recency half-life in seasons; Inf = all seasons equal (default: 3 or 5 helped 2021-26 but not 2016-19)

prep <- function(d) {
  lr <- function(x) log(pmax(x, 1))
  d %>% group_by(Year) %>% mutate(
    BPI = coalesce(BPI, KP), TRK = coalesce(TRK, KP),
    l_net = lr(NET), l_qual = (lr(KP) + lr(BPI) + lr(TRK)) / 3,          # NET and the predictive average
    TIER = coalesce(TIER, KP), l_tier = lr(TIER), sr_tier = log(rank(l_tier)),   # TIER rank at Selection Sunday
    sr_net = log(rank(l_net)), sr_qual = log(rank(l_qual)), sr_wab = log(rank(-WAB)), sr_q1w = log(rank(-Q1_W)),
    wpct = W / (W + L), wl = W - L, conf_wpct = Conf_W / pmax(Conf_W + Conf_L, 1),
    sub500 = as.integer(conf_wpct < 0.5), l15 = as.integer(L >= 15),
    bad_l = Q3_L + Q4_L, l_ap = log(pmin(coalesce(AP, 40), 40)), ranked = as.integer(coalesce(AP, 99) <= 25),
    in_field = as.integer(!is.na(Seed))) %>% ungroup()
}
AL_F <- c("l_net", "sr_net", "l_qual", "sr_qual", "WAB", "sr_wab", "Q1A_W", "Q1_W", "Q1_L", "Q2_W", "Q2_L", "bad_l",
          "sr_q1w", "wpct", "L", "wl", "conf_wpct", "sub500", "l15", "l_ap", "l_tier", "sr_tier")
SD_F <- c(AL_F, "Champ", "ranked")

# pairwise ranking model: P(i ahead of j) = logistic(w . (x_i - x_j)), ridge penalty, no intercept
fit_rank <- function(tr, feats, label, C) {
  M <- as.matrix(tr[, feats]); mu <- colMeans(M); s <- apply(M, 2, sd); s[s == 0] <- 1
  X <- list(); W <- list(); ymax <- max(tr$Year)
  for (yr in unique(tr$Year)) {
    g <- tr[tr$Year == yr, ]; x <- scale(as.matrix(g[, feats]), mu, s); y <- g[[label]]
    ij <- which(outer(y, y, ">"), arr.ind = TRUE)
    if (nrow(ij)) {
      X[[length(X) + 1]] <- x[ij[, 1], , drop = FALSE] - x[ij[, 2], , drop = FALSE]
      W[[length(W) + 1]] <- rep(0.5^((ymax - yr) / HALF), nrow(ij))      # recent seasons count more
    }
  }
  X <- do.call(rbind, X); W <- unlist(W); W <- W / mean(W)
  X <- rbind(X, -X); Y <- rep(c(1, 0), each = nrow(X) / 2); W <- c(W, W)
  m <- glmnet(X, Y, weights = W, family = "binomial", alpha = 0, lambda = 1 / (C * nrow(X)), intercept = FALSE, standardize = FALSE)
  w <- as.vector(coef(m))[-1]
  list(w = setNames(w, feats), score = function(d) as.vector(scale(as.matrix(d[, feats]), mu, s) %*% w))
}

fit_models <- function(tr) {
  al_tr <- tr %>% filter(Champ == 0, Ineligible == 0, NET <= 120)
  sd_tr <- tr %>% filter(in_field == 1) %>% mutate(lab = -coalesce(Overall_Seed, Seed * 100))
  list(al = fit_rank(al_tr, AL_F, "in_field", 0.1), sd = fit_rank(sd_tr, SD_F, "lab", 0.3))
}

build_bracket <- function(te, mods, field_size) {
  champs <- te %>% filter(Champ == 1)
  cand <- te %>% filter(Champ == 0, Ineligible == 0)
  cand$al <- mods$al$score(cand)
  picks <- cand %>% arrange(desc(al)) %>% head(field_size - nrow(champs))
  field <- bind_rows(champs, picks)
  field$ss <- mods$sd$score(field)
  n_pi <- c("65" = 2, "68" = 4, "76" = 12)[[as.character(field_size)]]     # lowest champions that play in
  n_pia <- c("65" = 0, "68" = 4, "76" = 12)[[as.character(field_size)]]    # last at-large teams that play in
  lfi <- if (n_pia > 0) tail(picks$Team, n_pia) else character(0)
  pi16 <- field %>% filter(Champ == 1) %>% arrange(ss) %>% head(n_pi) %>% pull(Team)
  slots <- list(); used <- c()
  for (g in list(lfi, pi16)) {
    if (!length(g)) next
    gg <- field %>% filter(Team %in% g) %>% arrange(desc(ss))
    for (k in seq(1, nrow(gg), 2)) {
      slots[[length(slots) + 1]] <- list(v = mean(gg$ss[k:(k + 1)]), t = gg$Team[k:(k + 1)], pi = 1)
      used <- c(used, gg$Team[k:(k + 1)])
    }
  }
  for (i in which(!field$Team %in% used)) slots[[length(slots) + 1]] <- list(v = field$ss[i], t = field$Team[i], pi = 0)
  o <- order(-sapply(slots, `[[`, "v"))
  sl <- do.call(rbind, lapply(seq_along(o), function(k)
    data.frame(Team = slots[[o[k]]]$t, Pred_Seed = (k - 1) %/% 4 + 1, Play_In = slots[[o[k]]]$pi)))
  field %>% left_join(sl, by = "Team") %>% arrange(Pred_Seed, desc(ss))
}

score <- function(te, field) {
  truth <- te %>% filter(in_field == 1)
  f <- field %>% filter(Team %in% truth$Team) %>% select(Team, Pred_Seed) %>% left_join(truth %>% select(Team, True = Seed), by = "Team")
  e <- abs(f$Pred_Seed - f$True)
  data.frame(Year = te$Year[1], teams = nrow(f), exact = sum(e == 0), off1 = sum(e == 1),
             paymon = 3 * nrow(f) + 3 * sum(e == 0) + sum(e == 1),
             wrong_in = paste(setdiff(field$Team, truth$Team), collapse = ", "),
             left_out = paste(setdiff(truth$Team[truth$Champ == 0], field$Team), collapse = ", "))
}

H <- prep(read_csv(hist_path, show_col_types = FALSE))

if (length(args) >= 2 && args[1] == "predict") {
  new <- prep(read_csv(args[2], show_col_types = FALSE))
  size <- if (length(args) >= 3) as.integer(args[3]) else 76
  out <- build_bracket(new, fit_models(H), size)
  write_csv(out %>% select(Pred_Seed, Play_In, Team, Conf, Champ, NET, KP, WAB, Q1_W, Q1_L, W, L), "predicted_bracket.csv")
  cat("Wrote predicted_bracket.csv (", size, "teams )\n")
  quit(save = "no")
}

# ---------- backtest ----------
years <- sort(unique(H$Year))
run <- function(mode) {
  do.call(rbind, lapply(years, function(y) {
    if (mode == "walk" && y < 2012) return(NULL)
    tr <- if (mode == "walk") H %>% filter(Year < y) else H %>% filter(Year != y)
    te <- H %>% filter(Year == y)
    score(te, build_bracket(te, fit_models(tr), sum(te$in_field)))
  }))
}
summ <- function(r, lab) {
  b <- function(x) sprintf("teams %d/%d  exact %.1f%%  within 1 %.1f%%  Paymon/yr %.1f", sum(x$teams), 68L * nrow(x),
                           100 * sum(x$exact) / sum(x$teams), 100 * sum(x$exact + x$off1) / sum(x$teams), mean(x$paymon))
  cat(lab, "\n  2021-26:", b(r[r$Year >= 2021, ]), "\n  2016-19:", b(r[r$Year %in% 2016:2019, ]), "\n")
}
walk <- run("walk"); loso <- if (Sys.getenv("WALK_ONLY") == "1") walk else run("loso")
summ(walk, "WALK-FORWARD (train on earlier seasons only)"); summ(loso, "LEAVE-ONE-SEASON-OUT")
print(walk %>% filter(Year >= 2021) %>% select(Year, teams, exact, off1, paymon, wrong_in, left_out), row.names = FALSE)
cat("\nBracket Matrix consensus, same scoring: 2022 370 | 2023 379 | 2024 342 | 2025 366 | 2026 388\n")
cat("Average bracketologist:                  2022 347 | 2023 357 | 2024 339 | 2025 355 | 2026 371\n")
write_csv(walk, "backtest_walkforward.csv"); write_csv(loso, "backtest_loso.csv")
m <- fit_models(H)
cat("\nAt-large weights (per standard deviation; higher = more likely in):\n"); print(round(sort(m$al$w, decreasing = TRUE), 2))
cat("\nSeed weights (per standard deviation; higher = better seed):\n"); print(round(sort(m$sd$w, decreasing = TRUE), 2))
