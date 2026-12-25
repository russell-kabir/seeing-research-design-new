# =============================================================================
# Makes app/data/reading_demo.csv, the simulated reading study on the
# Correlation & R² tab. Run from the top folder:  Rscript data-raw/make_reading_demo.R
#
# No row describes a real person, and no participant records are read by this script.
# The means, SDs and correlations below are round numbers. They were chosen to resemble,
# roughly, the overall pattern among Japanese readers in the ENRO project (Siegelman et
# al., 2024). Do not report results from this file as findings about real readers.
# =============================================================================
RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(2026)
n <- 150
v <- c("read_comp_score", "vocab_score", "lisn_score", "grammar_score", "spell_score", "lextale_score", "ld_score",
       "ortho_score", "segment_score", "rate_mean", "motivation", "eng_read_proficiency", "eng_speech_proficiency")
# target correlations (lower triangle, row by row)
R <- diag(length(v)); dimnames(R) <- list(v, v)
R[upper.tri(R)] <- c(
  .5,
  .4, .5,
  .3, .4, .3,
  .3, .5, .4, .3,
  .4, .4, .4, .4, .3,
  .4, .4, .4, .4, .3, .6,
  .3, .3, .2, .2, .3, .3, .3,
  .4, .3, .3, .2, .3, .3, .3, .3,
 -.3, .1,  0,  0, .1,  0,  0, .1, -.1,
  .2, .3, .2, .1, .2, .1, .1, .1, .2,  0,
  .2, .3, .2, .2, .3, .2, .2, .2, .1,  0, .2,
  .2, .5, .3, .3, .4, .3, .3, .3, .2, .1, .2, .7)
R[lower.tri(R)] <- t(R)[lower.tri(R)]
stopifnot(min(eigen(R)$values) > 0)
# draw, then rotate so the sample correlations equal the targets before rounding
Z <- scale(matrix(rnorm(n * length(v)), n)); Z <- Z %*% solve(chol(cov(Z))) %*% chol(R)
colnames(Z) <- v
clip <- function(x, lo, hi) pmin(pmax(x, lo), hi)
prop <- function(z, m, s, items) round(clip(round((m + s * z) * items), 0, items) / items, 4)   # proportion correct on a test with this many items
d <- data.frame(
  id = sprintf("SIM%03d", seq_len(n)),
  gender = sample(rep(c("female", "male"), length.out = n)),
  year = sample(rep(c("1st year", "2nd year", "3rd year", "4th year"), times = c(50, 45, 35, 20))),
  read_comp_score = prop(Z[, "read_comp_score"], .60, .15, 45),
  vocab_score = round(clip(33 + 9 * Z[, "vocab_score"], 0, 80)),
  lisn_score = prop(Z[, "lisn_score"], .40, .13, 25),
  grammar_score = prop(Z[, "grammar_score"], .55, .11, 30),
  spell_score = prop(Z[, "spell_score"], .70, .08, 44),
  lextale_score = prop(Z[, "lextale_score"], .60, .09, 60),
  ld_score = round(clip(.68 + .08 * Z[, "ld_score"], 0, 1), 3),
  ortho_score = prop(Z[, "ortho_score"], .82, .08, 30),
  segment_score = round(clip(23 + 9 * Z[, "segment_score"], 0, 60)),
  rate_mean = round(exp(log(145) + .25 * Z[, "rate_mean"]), 1),
  motivation = round(clip(3.2 + .5 * Z[, "motivation"], 1, 5), 1),
  eng_read_proficiency = round(clip(4 + Z[, "eng_read_proficiency"], 1, 7)),
  eng_speech_proficiency = round(clip(3.6 + Z[, "eng_speech_proficiency"], 1, 7)))
# a few blanks, so students see n change from pair to pair
for (k in c("lisn_score", "lextale_score", "ld_score", "rate_mean")) d[[k]][sample(n, 5)] <- NA
write.csv(d, "app/data/reading_demo.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
num <- d[v]; cat("largest gap between target and sample r:", round(max(abs(cor(num, use = "pairwise") - R)), 3), "\n")
cat("vocab x reading r =", round(cor(d$vocab_score, d$read_comp_score), 3), " rate x reading r =", round(cor(d$rate_mean, d$read_comp_score, use = "complete"), 3), "\n")
