# =============================================================================
# A20 — Checks of the block design of the playback
# Every batch heard the six functional-type blocks in the same order, with the
# six recordings randomised within each block. Block position therefore
# coincides with functional type. Four checks use the order structure that the
# ratings do contain:
#   1. functional type added to each adopted model as a six-level fixed
#      factor (ML delta-AIC, REML Satterthwaite F), with the adopted
#      coefficients re-estimated in that model;
#   2. the linear block-position trend under the order used, compared with the
#      same 1-df ML statistic under all 720 assignments of the six blocks to
#      serial positions;
#   3. position within block as a six-level factor (ML likelihood-ratio test);
#   4. leave-one-block-out validation of recording means (held-out recording
#      effects set to zero, listener effects from the training blocks).
# One test per outcome per check, reported with unadjusted p values.
# Feeds the lower part of Supplementary Table S10.
# =============================================================================

source(file.path("code", "helpers.R"))

OUT <- outdir("a20_block_design")

ADOPTED <- list(
  ISOP = c("LAeq", "T50", "Type2_SNS"),
  ISOE = c("LCLA", "T50", "AI50", "LA10LA90", "Type1_AFS")
)
# Position within block as a factor, on a copy passed explicitly to the fits.
obs_pos <- obs %>% mutate(BlockPosF = factor(BlockPos))

# Block position and functional type are one factor: six recordings per pair.
alias <- obs %>% distinct(StimID, FuncCode, BlockOrder) %>% count(BlockOrder, FuncCode)
stopifnot(nrow(alias) == 6, all(alias$n == 6))
write_outcome(alias, file.path(OUT, "aliasing_block_type.csv"))

# ---- 1. Functional type as a fixed factor -----------------------------------
ci_tab <- function(m, label) {
  s <- as.data.frame(summary(m)$coefficients)
  s$term <- rownames(s)
  s %>% transmute(model = label, term, B = Estimate, SE = `Std. Error`, df,
                  lo = Estimate - qt(0.975, df) * `Std. Error`,
                  hi = Estimate + qt(0.975, df) * `Std. Error`,
                  p = `Pr(>|t|)`)
}
type_lrt <- list()
type_coef <- list()
for (y in names(ADOPTED)) {
  f <- ADOPTED[[y]]
  a0 <- fit_crossed(y, f)
  a1 <- fit_crossed(y, c(f, "FuncCode"))
  r0 <- fit_crossed(y, f, REML = TRUE)
  r1 <- fit_crossed(y, c(f, "FuncCode"), REML = TRUE)
  lr <- anova(a0, a1)
  fa <- anova(r1)["FuncCode", ]
  type_lrt[[y]] <- tibble(outcome = y, base = "adopted",
                          AIC_base = AIC(a0), AIC_plus_type = AIC(a1),
                          dAIC = AIC(a1) - AIC(a0),
                          chisq = lr$Chisq[2], df = lr$Df[2],
                          p = lr$`Pr(>Chisq)`[2],
                          F_satt = fa$`F value`, F_dendf = fa$DenDF,
                          p_F = fa$`Pr(>F)`)
  type_coef[[y]] <- bind_rows(ci_tab(r0, "adopted"),
                              ci_tab(r1, "adopted + functional type")) %>%
    filter(term %in% f) %>%
    mutate(outcome = y, .before = 1)
}
write_outcome(bind_rows(type_lrt), file.path(OUT, "type_fixed_factor_lrt.csv"))
write_outcome(bind_rows(type_coef), file.path(OUT, "type_fixed_factor_coefficients.csv"))

# ---- 2. The order used against all 720 block orders -------------------------
perms <- function(v) {
  if (length(v) <= 1) return(list(v))
  out <- list()
  for (i in seq_along(v)) for (p in perms(v[-i])) out[[length(out) + 1]] <- c(v[i], p)
  out
}
P <- perms(1:6)
stopifnot(length(P) == 720)
perm_res <- list()
for (y in names(ADOPTED)) {
  f <- ADOPTED[[y]]
  ll0 <- as.numeric(logLik(fit_crossed(y, f)))
  res <- parallel::mclapply(seq_along(P), function(i) {
    d <- obs
    d$PosPerm <- P[[i]][d$BlockOrder]
    m <- fit_crossed(y, c(f, "PosPerm"), data = d)
    c(B = unname(fixef(m)["PosPerm"]), chisq = 2 * (as.numeric(logLik(m)) - ll0))
  }, mc.cores = 4)
  perm_res[[y]] <- as_tibble(do.call(rbind, res)) %>%
    mutate(outcome = y, assignment = vapply(P, paste, "", collapse = ""),
           observed = assignment == "123456")
}
perm_res <- bind_rows(perm_res)
write_outcome(perm_res, file.path(OUT, "position_reassignment_720.csv"))
perm_sum <- perm_res %>% group_by(outcome) %>%
  summarise(B_obs = B[observed], chisq_obs = chisq[observed],
            p_reassignment = mean(chisq >= chisq_obs - 1e-10),
            rank_of_720 = sum(chisq >= chisq_obs - 1e-10), .groups = "drop")
write_outcome(perm_sum, file.path(OUT, "position_reassignment_summary.csv"))

# ---- 3. Position within block -----------------------------------------------
within <- purrr::map_dfr(names(ADOPTED), function(y) {
  f <- ADOPTED[[y]]
  base <- fit_crossed(y, f, data = obs_pos)
  mc <- fit_crossed(y, c(f, "BlockPosF"), data = obs_pos)
  lc <- anova(base, mc)
  tibble(outcome = y, test = "categorical position (5 df)",
         dAIC = AIC(mc) - AIC(base), chisq = lc$Chisq[2], df = lc$Df[2],
         p = lc$`Pr(>Chisq)`[2])
})
write_outcome(within, file.path(OUT, "within_block_position.csv"))

# ---- 4. Leave-one-block-out validation --------------------------------------
cv <- list()
for (y in names(ADOPTED)) for (v in c("adopted", "null")) for (b in 1:6) {
  train <- obs[obs$BlockOrder != b, ]
  test <- obs[obs$BlockOrder == b, ]
  m <- fit_crossed(y, if (v == "adopted") ADOPTED[[y]] else character(0),
                   data = train, REML = TRUE)
  cv[[length(cv) + 1]] <- tibble(
    outcome = y, variant = v, block = b, StimID = as.character(test$StimID),
    observed = test[[y]],
    predicted = as.numeric(predict(m, newdata = test, re.form = ~(1 | SubjID),
                                   allow.new.levels = TRUE)))
}
cv_means <- bind_rows(cv) %>%
  group_by(outcome, variant, block, StimID) %>%
  summarise(observed = mean(observed), predicted = mean(predicted), .groups = "drop")
cv_sum <- cv_means %>% group_by(outcome, variant) %>%
  summarise(r = cor(observed, predicted),
            R2_pred = 1 - sum((observed - predicted)^2) /
              sum((observed - mean(observed))^2),
            rmse = sqrt(mean((observed - predicted)^2)), .groups = "drop")
write_outcome(cv_means, file.path(OUT, "block_cv_recording_means.csv"))
write_outcome(cv_sum, file.path(OUT, "block_cv_summary.csv"))

cat("\n== Functional type as a fixed factor ==\n")
print(as.data.frame(bind_rows(type_lrt)), digits = 4)
cat("\n== Order used against all 720 block orders ==\n")
print(as.data.frame(perm_sum), digits = 4)
cat("\n== Position within block ==\n")
print(as.data.frame(within), digits = 4)
cat("\n== Leave-one-block-out validation ==\n")
print(as.data.frame(cv_sum), digits = 4)
