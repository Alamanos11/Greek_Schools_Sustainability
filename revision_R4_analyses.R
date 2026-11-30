# =====================================================================
#  REVISION ANALYSES (Round 2, Reviewer 3) — Education for Sustainability,
#  Democracy & Equality in Greek Primary Education (N = 391)
#
#  Additional analyses requested in the second-round report. Self-contained:
#  rebuilds the construct scores exactly as in revision_R3_analyses.R.
#
#   U1  Cost x perceived-barriers cross-level interaction: 95% CIs in the
#       linear and ordinal models, 90% CIs, the smallest slope difference
#       that can be excluded (two one-sided tests) and the interaction this
#       design detects with 80% power
#   U2  Perceived barriers with the nine items of the archived questionnaire
#       (BAR_1-BAR_9) against the ten-item score: alpha, omega, correlations,
#       Model 1, Model 2, path model in both orderings, cross-level
#       interaction, blocks, comparison by period
#   U3  Critical stance: correlation of each item with both practice scales
#       and self-rated implementation
#   U4  Endorsement of each barrier by period of response
#   U5  Degrees of freedom for the 7-item crossed random-effects model:
#       Satterthwaite and Kenward-Roger
# =====================================================================
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(lme4); library(lmerTest)
})
set.seed(2026)
options(width = 200)

PROJECT_DIR <- Sys.getenv("ESD_PROJECT_DIR", getwd())
DATA_FILE   <- "national_N391_teaching_dataset.csv"
if (!file.exists(file.path(PROJECT_DIR, DATA_FILE)))
  stop("Cannot find ", DATA_FILE, " in ", PROJECT_DIR,
       ". Set ESD_PROJECT_DIR or the working directory to the data folder.", call. = FALSE)
OUT <- file.path(PROJECT_DIR, "results_revision_R4"); dir.create(OUT, showWarnings = FALSE)
op   <- function(f) file.path(OUT, f)
step <- function(n, what) cat(sprintf("\n\n==================== [%s] %s ====================\n", n, what))
r3   <- function(x) round(x, 3)
cat("Project dir :", PROJECT_DIR, "\nR version   :", R.version.string, "\n")

# ---------------------------------------------------------------------
# STEP 1 — IMPORT AND CONSTRUCT SCORES (as in revision_R3_analyses.R)
# ---------------------------------------------------------------------
step("1", "Import and construct scores")
d <- readr::read_csv(file.path(PROJECT_DIR, DATA_FILE),
                     locale = readr::locale(encoding = "UTF-8"), show_col_types = FALSE)
stopifnot(nrow(d) == 391)
d <- d %>% mutate(
  gender           = factor(gender, levels = c("Female", "Male")),
  age              = factor(age, levels = c("22-30", "31-40", "41-50", "51+")),
  years_experience = factor(years_experience, levels = c("0-5", "6-10", "11-20", "21+")),
  education_level  = factor(education_level, levels = c("Bachelor's", "Master's", "Doctorate")),
  school_area      = factor(school_area, levels = c("Urban", "Semi-urban", "Rural")),
  training_sustainability = factor(training_sustainability, levels = c("No", "Yes")),
  training_democracy      = factor(training_democracy,      levels = c("No", "Yes")),
  rfcdc_known             = factor(rfcdc_known,             levels = c("No", "Yes")),
  specialty_grp = case_when(
    grepl("PE70 SEN|PE71|Special Education", specialty) ~ "Special education",
    grepl("PE70|Primary Teacher", specialty)            ~ "Generalist primary",
    TRUE                                                ~ "Subject specialist") %>%
    factor(levels = c("Generalist primary", "Special education", "Subject specialist")))
rev_items <- c("BEL_3", "BEL_5", "BEL_7", "BEL_9", "ESD_3", "ESD_7", "EQD_3", "EQD_5", "EQD_9")
for (v in rev_items) d[[paste0("r", v)]] <- 6 - d[[v]]
d$rBEL_6 <- 6 - d$BEL_6
bel_ideal <- c("BEL_1", "BEL_2", "BEL_4", "BEL_8")
bel_crit  <- c("rBEL_3", "rBEL_5", "rBEL_6", "rBEL_7", "rBEL_9")
esd_set   <- c("ESD_1", "ESD_2", "rESD_3", "ESD_4", "ESD_5", "ESD_6", "rESD_7", "ESD_8", "ESD_9")
eqd_set   <- c("EQD_1", "EQD_2", "rEQD_3", "EQD_4", "rEQD_5", "EQD_6", "EQD_7", "EQD_8", "rEQD_9")
bar10     <- paste0("BAR_", 1:10)       # score used in the first two versions of the paper
bar9      <- paste0("BAR_", 1:9)        # items of the archived questionnaire
app_self  <- c("APP_1", "APP_2", "APP_3", "APP_4", "APP_5", "APP_9")
sc <- function(cols) rowMeans(d[, cols])
cm <- function(x) x - mean(x)
d <- d %>% mutate(IDEAL = sc(bel_ideal), CRIT = sc(bel_crit), ESD = sc(esd_set), EQD = sc(eqd_set),
                  BAR10 = sc(bar10), BAR9 = sc(bar9), APP = sc(app_self),
                  IDEALc = cm(IDEAL), CRITc = cm(CRIT), ESDc = cm(ESD))
d$date    <- as.Date(substr(d$timestamp, 1, 10))
d$period3 <- cut(d$date, breaks = as.Date(c("2026-05-01", "2026-07-01", "2026-09-01", "2026-10-01")),
                 labels = c("May-June", "July-August", "September"), right = FALSE)
bg <- "gender + age + years_experience + education_level + school_area + specialty_grp + training_sustainability + training_democracy + rfcdc_known"

cc <- readr::read_csv(file.path(PROJECT_DIR, "item_cost_coding.csv"), show_col_types = FALSE) %>%
  filter(domain != "Belief")
modal <- function(x) { t <- table(x); as.numeric(names(t)[which.max(t)]) }
cc$cost <- apply(cc[, c("rater1", "rater2", "rater3")], 1, modal)
d$resp <- factor(seq_len(nrow(d)))

make_long <- function(barvar) {
  d$BARz <- as.numeric(scale(d[[barvar]]))
  d %>% select(resp, BARz, all_of(cc$item)) %>%
    pivot_longer(all_of(cc$item), names_to = "item", values_to = "y") %>%
    left_join(cc %>% select(item, cost, domain), by = "item") %>%
    mutate(item = factor(item), yo = factor(y, ordered = TRUE), costc = cost - 2)
}

# ---------------------------------------------------------------------
# U1 — CROSS-LEVEL INTERACTION: INTERVALS, EQUIVALENCE, SENSITIVITY
# ---------------------------------------------------------------------
step("U1", "Cost x perceived barriers: 95% and 90% intervals, equivalence and sensitivity")
xlevel <- function(barvar) {
  long <- make_long(barvar); long_esd <- filter(long, domain == "ESD practice")
  fits <- list(
    "LMM, 13 items"            = lmerTest::lmer(y ~ costc * BARz + (1 + costc | resp) + (1 | item), data = long, REML = TRUE),
    "LMM, 7 ESD items"         = lmerTest::lmer(y ~ costc * BARz + (1 + costc | resp) + (1 | item), data = long_esd, REML = TRUE),
    "LMM, 13 items + domain"   = lmerTest::lmer(y ~ costc * BARz + domain + (1 + costc | resp) + (1 | item), data = long, REML = TRUE))
  out <- do.call(rbind, lapply(names(fits), function(nm) {
    f <- fits[[nm]]; s <- summary(f)$coefficients["costc:BARz", ]
    est <- s["Estimate"]; se <- s["Std. Error"]; df <- s["df"]
    vc <- as.data.frame(VarCorr(f))
    sdsl <- vc$sdcor[vc$grp == "resp" & vc$var1 == "costc" & is.na(vc$var2)]
    data.frame(score = barvar, model = nm, cost_slope = fixef(f)["costc"], b = est, se = se, df = df, p = s["Pr(>|t|)"],
               lo95 = est - qt(.975, df) * se, hi95 = est + qt(.975, df) * se,
               lo90 = est - qt(.95, df) * se,  hi90 = est + qt(.95, df) * se,
               excluded_beyond = max(abs(est - qt(.95, df) * se), abs(est + qt(.95, df) * se)),
               detectable_80 = (qt(.975, df) + qt(.80, df)) * se,
               slope_sd = sdsl, row.names = NULL)
  }))
  clx <- ordinal::clmm(yo ~ costc * BARz + (1 | resp) + (1 | item), data = long, nAGQ = 1)
  s <- summary(clx)$coefficients["costc:BARz", ]
  ord <- data.frame(score = barvar, model = "CLMM (ordinal logit), 13 items", cost_slope = coef(clx)["costc"],
                    b = s[1], se = s[2], df = NA, p = s[4],
                    lo95 = s[1] - 1.96 * s[2], hi95 = s[1] + 1.96 * s[2],
                    lo90 = s[1] - 1.645 * s[2], hi90 = s[1] + 1.645 * s[2],
                    excluded_beyond = max(abs(s[1] - 1.645 * s[2]), abs(s[1] + 1.645 * s[2])),
                    detectable_80 = (1.96 + 0.8416) * s[2], slope_sd = NA, row.names = NULL)
  rbind(out, ord)
}
u1 <- rbind(xlevel("BAR9"), xlevel("BAR10"))
u1$excluded_pct_of_slope <- 100 * u1$excluded_beyond / abs(u1$cost_slope)
u1$excluded_pct_of_slope_sd <- 100 * u1$excluded_beyond / u1$slope_sd
u1o <- u1; u1o[, -(1:2)] <- signif(u1o[, -(1:2)], 3); print(u1o, row.names = FALSE)
cat("CLMM rows: b, CI and excluded bound are log-odds per level per SD of barriers; odds ratios:\n")
for (i in which(grepl("CLMM", u1$model)))
  cat(" ", u1$score[i], ": OR =", r3(exp(u1$b[i])), "95% CI [", r3(exp(u1$lo95[i])), ",", r3(exp(u1$hi95[i])), "]; 90% CI [",
      r3(exp(u1$lo90[i])), ",", r3(exp(u1$hi90[i])), "]\n")
write.csv(u1, op("U1_cross_level_interaction.csv"), row.names = FALSE)

# TOST curve for the 13-item linear model (score of record)
cat("\nTwo one-sided tests for the 13-item interaction (per SD of barriers), score of record:\n")
for (barvar in c("BAR9", "BAR10")) {
  r <- u1[u1$score == barvar & u1$model == "LMM, 13 items", ]
  for (D in c(0.04, 0.05, 0.06, 0.08, 0.10)) {
    pL <- pt((r$b + D) / r$se, r$df, lower.tail = FALSE); pU <- pt((r$b - D) / r$se, r$df)
    cat(sprintf("  %s  bound +/-%.2f: p_TOST = %.4f\n", barvar, D, max(pL, pU)))
  }
}

# ---------------------------------------------------------------------
# U2 — NINE-ITEM VERSUS TEN-ITEM BARRIERS SCORE
# ---------------------------------------------------------------------
step("U2", "Perceived barriers: nine items (archived questionnaire) vs ten items")
alpha_of <- function(cols) psych::alpha(d[, cols], check.keys = FALSE, warnings = FALSE)$total$raw_alpha
omega_tot <- function(cols) {
  f <- lavaan::cfa(paste("F =~", paste(cols, collapse = " + ")), data = d, estimator = "MLR", std.lv = TRUE)
  pe <- lavaan::parameterEstimates(f)
  l <- pe$est[pe$op == "=~"]; th <- pe$est[pe$op == "~~" & pe$lhs == pe$rhs & pe$lhs != "F"]
  sum(l)^2 / (sum(l)^2 + sum(th))
}
mean_r <- function(cols) { m <- cor(d[, cols]); mean(m[upper.tri(m)]) }
cat("r(BAR9, BAR10) =", r3(cor(d$BAR9, d$BAR10)), "\n")
cat("BAR_10 alone: M =", r3(mean(d$BAR_10)), "SD =", r3(sd(d$BAR_10)), "; % 4-5 =", round(100 * mean(d$BAR_10 >= 4), 1),
    "; item-rest r with BAR_1-9 =", r3(cor(d$BAR_10, d$BAR9)), "\n")

summ <- function(barvar, cols) {
  d$BARc <- cm(d[[barvar]]); d$BARv <- d[[barvar]]
  m1  <- lm(EQD ~ IDEALc + CRITc + ESDc + BARc, data = d)
  h1  <- lmtest::coeftest(m1, vcov = sandwich::vcovHC(m1, type = "HC3"))
  ci1 <- lmtest::coefci(m1, vcov. = sandwich::vcovHC(m1, type = "HC3"))
  beta <- coef(lm(scale(EQD) ~ scale(IDEAL) + scale(CRIT) + scale(ESD) + scale(BARv), data = d))[5]
  sr2  <- summary(m1)$r.squared - summary(lm(EQD ~ IDEALc + CRITc + ESDc, data = d))$r.squared
  m2  <- lm(EQD ~ IDEALc + CRITc + ESDc + BARc + ESDc:BARc, data = d)
  h2  <- lmtest::coeftest(m2, vcov = sandwich::vcovHC(m2, type = "HC3"))
  bo  <- boot::boot(d, function(dd, i) coef(lm(EQD ~ IDEALc + CRITc + ESDc + BARc + ESDc:BARc, data = dd[i, ])), R = 5000)
  bci <- boot::boot.ci(bo, index = 6, type = "bca")$bca[4:5]
  # path model, both orderings (5,000 bootstrap resamples, percentile intervals)
  dp <- d %>% mutate(BAR = BARv)
  orig <- 'ESD ~ a1*IDEAL + a2*CRIT + a3*BAR
           EQD ~ b*ESD + c1*IDEAL + c2*CRIT + c3*BAR
           ind := a3*b
           tot := c3 + a3*b
           prop := (a3*b)/(c3 + a3*b)'
  rev  <- 'EQD ~ a1*IDEAL + a2*CRIT + a3*BAR
           ESD ~ b*EQD + c1*IDEAL + c2*CRIT + c3*BAR
           ind := a3*b
           tot := c3 + a3*b
           prop := (a3*b)/(c3 + a3*b)'
  fo <- lavaan::sem(orig, data = dp, se = "bootstrap", bootstrap = 5000)
  fr <- lavaan::sem(rev,  data = dp, se = "bootstrap", bootstrap = 5000)
  g  <- function(f, lab) { p <- lavaan::parameterEstimates(f, boot.ci.type = "perc"); p[p$label == lab, c("est", "ci.lower", "ci.upper")] }
  # blocks (Figure 3b)
  R2 <- function(f) summary(lm(as.formula(paste("EQD ~", f)), data = dp))$r.squared
  full <- R2(paste(bg, "+ IDEAL + CRIT + BAR + ESD"))
  # period
  aovp <- summary(aov(dp$BAR ~ dp$period3))[[1]]
  bm <- dp$BAR[dp$period3 == "May-June"]; bl <- dp$BAR[dp$period3 != "May-June"]
  dper <- (mean(bl) - mean(bm)) / sqrt(((length(bm) - 1) * var(bm) + (length(bl) - 1) * var(bl)) / (length(bm) + length(bl) - 2))
  m1p <- lm(EQD ~ (IDEALc + CRITc + ESDc + BARc) * period3, data = d)
  ap  <- anova(m1, m1p)
  data.frame(
    quantity = c("k", "alpha", "omega", "mean inter-item r", "M", "SD",
                 "r with idealistic beliefs", "r with critical stance", "r with ESD practice", "r with democratic practice", "r with self-rated implementation",
                 "Model 1: idealistic beliefs b", "Model 1: critical stance b", "Model 1: ESD practice b", "Model 1: barriers b", "Model 1: barriers HC3 SE",
                 "Model 1: barriers 95% CI low", "Model 1: barriers 95% CI high", "Model 1: barriers beta", "Model 1: barriers sr2", "Model 1: R2",
                 "Model 2: interaction b", "Model 2: interaction HC3 p", "Model 2: BCa low", "Model 2: BCa high", "Model 2: delta R2",
                 "Path: a3 (barriers -> ESD)", "Path: direct c3", "Path: indirect", "Path: indirect CI low", "Path: indirect CI high", "Path: total", "Path: proportion indirect",
                 "Reverse: indirect via democratic", "Reverse: indirect CI low", "Reverse: indirect CI high", "Reverse: total barriers -> ESD", "Reverse: proportion indirect",
                 "Blocks: perceptions alone R2", "Blocks: perceptions after background dR2", "Blocks: perceptions entered last dR2", "Blocks: full R2",
                 "Period: M May-June", "Period: M July-August", "Period: M September", "Period: ANOVA p", "Period: d later vs May-June", "Period: Model 1 x period F", "Period: Model 1 x period p"),
    value = c(length(cols), alpha_of(cols), omega_tot(cols), mean_r(cols), mean(dp$BAR), sd(dp$BAR),
              cor(dp$BAR, d$IDEAL), cor(dp$BAR, d$CRIT), cor(dp$BAR, d$ESD), cor(dp$BAR, d$EQD), cor(dp$BAR, d$APP),
              h1[2, 1], h1[3, 1], h1[4, 1], h1[5, 1], h1[5, 2], ci1[5, 1], ci1[5, 2], beta, sr2, summary(m1)$r.squared,
              h2[6, 1], h2[6, 4], bci[1], bci[2], summary(m2)$r.squared - summary(m1)$r.squared,
              g(fo, "a3")$est, g(fo, "c3")$est, g(fo, "ind")$est, g(fo, "ind")$ci.lower, g(fo, "ind")$ci.upper, g(fo, "tot")$est, g(fo, "prop")$est,
              g(fr, "ind")$est, g(fr, "ind")$ci.lower, g(fr, "ind")$ci.upper, g(fr, "tot")$est, g(fr, "prop")$est,
              R2("IDEAL + CRIT + BAR"), R2(paste(bg, "+ IDEAL + CRIT + BAR")) - R2(bg), full - R2(paste(bg, "+ ESD")), full,
              tapply(dp$BAR, dp$period3, mean), aovp$`Pr(>F)`[1], dper, ap$F[2], ap$`Pr(>F)`[2]))
}
s9 <- summ("BAR9", bar9); s10 <- summ("BAR10", bar10)
u2 <- data.frame(quantity = s10$quantity, ten_items = s10$value, nine_items = s9$value)
u2$difference <- u2$nine_items - u2$ten_items
u2o <- u2; u2o[, -1] <- round(u2o[, -1], 4); print(u2o, row.names = FALSE)
write.csv(u2, op("U2_barriers_nine_vs_ten.csv"), row.names = FALSE)
xl <- u1[u1$model == "LMM, 13 items", c("score", "b", "se", "p", "lo95", "hi95")]
cat("\nCross-level interaction (13 items), nine vs ten:\n"); print(signif(xl[, -1], 3))

# ---------------------------------------------------------------------
# U3 — CRITICAL STANCE: ITEM-LEVEL CORRELATIONS
# ---------------------------------------------------------------------
step("U3", "Critical-stance items: correlations with the practice scales and self-rated implementation")
lab <- c(rBEL_3 = "Sustainability is mainly about recycling (R)", rBEL_5 = "ESD is already adequately implemented (R)",
         rBEL_6 = "I consider myself adequately trained (R*)", rBEL_7 = "Sustainability is difficult to integrate into the curriculum (R)",
         rBEL_9 = "ESD is not a priority compared with core subjects (R)")
u3 <- do.call(rbind, lapply(bel_crit, function(i) {
  rest <- rowMeans(d[, setdiff(bel_crit, i)])
  data.frame(item = i, statement = lab[[i]],
             r_ESD = cor(d[[i]], d$ESD), r_EQD = cor(d[[i]], d$EQD), r_APP = cor(d[[i]], d$APP),
             r_ESD_pos = cor(d[[i]], rowMeans(d[, c("ESD_1","ESD_2","ESD_4","ESD_5","ESD_6","ESD_8","ESD_9")])),
             r_EQD_pos = cor(d[[i]], rowMeans(d[, c("EQD_1","EQD_2","EQD_4","EQD_6","EQD_7","EQD_8")])),
             r_BAR9 = cor(d[[i]], d$BAR9), r_rest = cor(d[[i]], rest))
}))
u3 <- rbind(u3, data.frame(item = "CRIT", statement = "Five-item score", r_ESD = cor(d$CRIT, d$ESD), r_EQD = cor(d$CRIT, d$EQD),
                           r_APP = cor(d$CRIT, d$APP),
                           r_ESD_pos = cor(d$CRIT, rowMeans(d[, c("ESD_1","ESD_2","ESD_4","ESD_5","ESD_6","ESD_8","ESD_9")])),
                           r_EQD_pos = cor(d$CRIT, rowMeans(d[, c("EQD_1","EQD_2","EQD_4","EQD_6","EQD_7","EQD_8")])),
                           r_BAR9 = cor(d$CRIT, d$BAR9), r_rest = NA))
u3o <- u3; u3o[, 3:9] <- r3(u3o[, 3:9]); print(u3o, row.names = FALSE)
cat("Critical-stance score without the two self-appraisal items (rBEL_3, rBEL_7, rBEL_9): ")
d$CRIT3 <- rowMeans(d[, c("rBEL_3", "rBEL_7", "rBEL_9")])
cat("alpha =", r3(alpha_of(c("rBEL_3", "rBEL_7", "rBEL_9"))), "; r with CRIT =", r3(cor(d$CRIT3, d$CRIT)),
    "; r with ESD =", r3(cor(d$CRIT3, d$ESD)), "; with EQD =", r3(cor(d$CRIT3, d$EQD)), "; with APP =", r3(cor(d$CRIT3, d$APP)), "\n")
d$CRIT3c <- cm(d$CRIT3); d$BAR9c <- cm(d$BAR9)
m3c <- lm(EQD ~ IDEALc + CRIT3c + ESDc + BAR9c, data = d)
print(r3(lmtest::coeftest(m3c, vcov = sandwich::vcovHC(m3c, type = "HC3")))); cat("R2 =", r3(summary(m3c)$r.squared), "\n")
cat("Self-appraisal pair (rBEL_5, rBEL_6): r with each other =", r3(cor(d$rBEL_5, d$rBEL_6)), "\n")
write.csv(u3, op("U3_critical_stance_items.csv"), row.names = FALSE)

# ---------------------------------------------------------------------
# U4 — BARRIERS BY PERIOD OF RESPONSE
# ---------------------------------------------------------------------
step("U4", "Endorsement of each barrier (4-5) by period of response")
blab <- c(BAR_1 = "The curriculum leaves no room", BAR_2 = "I have not had enough training", BAR_3 = "There is not enough time",
          BAR_4 = "No suitable teaching materials exist", BAR_5 = "School leadership does not support it",
          BAR_6 = "Parents are uninterested or opposed", BAR_7 = "Classes are too large",
          BAR_8 = "There is no collaboration between colleagues", BAR_9 = "Assessment rewards cognitive attainment only")
print(table(d$period3))
u4 <- do.call(rbind, lapply(bar9, function(i) {
  p <- tapply(d[[i]] >= 4, d$period3, mean) * 100
  data.frame(item = i, barrier = blab[[i]], all = 100 * mean(d[[i]] >= 4),
             may_june = p[["May-June"]], july_august = p[["July-August"]], september = p[["September"]],
             p_chisq = suppressWarnings(chisq.test(table(d$period3, d[[i]] >= 4))$p.value))
}))
u4$p_BH <- p.adjust(u4$p_chisq, "BH"); u4 <- u4[order(-u4$all), ]
u4o <- u4; u4o[, 3:6] <- round(u4o[, 3:6], 1); u4o[, 7:8] <- signif(u4o[, 7:8], 3); print(u4o, row.names = FALSE)
cat("Rank correlation of the item ordering, May-June vs later:",
    r3(cor(u4$may_june, (u4$july_august * 153 + u4$september * 135) / 288, method = "spearman")), "\n")
cat("Obstacles endorsed by a majority, May-June:", sum(u4$may_june > 50), "of 9; July-August:", sum(u4$july_august > 50),
    "; September:", sum(u4$september > 50), "\n")
write.csv(u4, op("U4_barriers_by_period.csv"), row.names = FALSE)

# ---------------------------------------------------------------------
# U5 — DEGREES OF FREEDOM FOR THE 7-ITEM MODEL
# ---------------------------------------------------------------------
step("U5", "Cost slope with 7 and 13 items: Satterthwaite and Kenward-Roger degrees of freedom")
long <- make_long("BAR9"); long_esd <- filter(long, domain == "ESD practice")
for (nm in c("13 items", "7 ESD items")) {
  dat <- if (nm == "13 items") long else long_esd
  f <- lmerTest::lmer(y ~ costc + (1 | resp) + (1 | item), data = dat, REML = TRUE)
  sat <- summary(f, ddf = "Satterthwaite")$coefficients["costc", ]
  kr  <- summary(f, ddf = "Kenward-Roger")$coefficients["costc", ]
  cat(sprintf("%-12s b = %.3f  SE = %.3f | Satterthwaite df = %.2f, p = %.4f | Kenward-Roger df = %.2f, p = %.4f\n",
              nm, sat[1], sat[2], sat[3], sat[5], kr[3], kr[5]))
}

cat("\n\nDone. Session info:\n"); print(sessionInfo())
