args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
file_arg <- gsub("~\\+~", " ", file_arg)
script_dir <- dirname(normalizePath(file_arg))
package_root <- dirname(script_dir)
data_dir <- file.path(script_dir, "Data")
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

local_lib <- normalizePath(file.path(package_root, "..", "Rlib"),
                           mustWork = FALSE)
if (dir.exists(local_lib)) .libPaths(c(local_lib, .libPaths()))
suppressPackageStartupMessages(library(lme4))
suppressPackageStartupMessages(library(nlme))

pad <- function(x, n) c(unname(x), rep(NA_real_, max(0, n - length(x))))[seq_len(n)]
row <- function(example, model_class, method, fit, random_values) {
  fixed <- pad(lme4::fixef(fit), 3)
  random <- pad(random_values, 4)
  data.frame(
    Example = example, ModelClass = model_class, Method = method,
    Observations = nobs(fit),
    Fixed1 = fixed[1], Fixed2 = fixed[2], Fixed3 = fixed[3],
    Random1Variance = random[1], Random1Covariance = random[2],
    Random1Variance2 = random[3], Random2Variance = random[4],
    ResidualVariance = sigma(fit)^2,
    LogLikelihood = as.numeric(logLik(fit)), AIC = AIC(fit),
    stringsAsFactors = FALSE)
}

sleep_corr_reml <- lmer(Reaction ~ Days + (Days | Subject), sleepstudy, REML = TRUE)
sleep_corr_ml <- update(sleep_corr_reml, REML = FALSE)
sleep_ri_reml <- lmer(Reaction ~ Days + (1 | Subject), sleepstudy, REML = TRUE)
sleep_independent <- lmer(
  Reaction ~ Days + (1 | Subject) + (0 + Days | Subject), sleepstudy, REML = TRUE)
orthodont_corr <- lmer(distance ~ age + (age | Subject), Orthodont, REML = TRUE)
rail_ri <- lmer(travel ~ 1 + (1 | Rail), Rail, REML = TRUE)
dyestuff_ml <- lmer(Yield ~ 1 + (1 | Batch), Dyestuff, REML = FALSE)
penicillin_crossed <- lmer(
  diameter ~ 1 + (1 | plate) + (1 | sample), Penicillin, REML = TRUE)
pastes_nested <- lmer(
  strength ~ 1 + (1 | batch) + (1 | batch:cask), Pastes, REML = TRUE)

orange_nl <- nlmer(
  circumference ~ SSlogis(age, Asym, xmid, scal) ~ Asym | Tree,
  Orange, start = c(Asym = 200, xmid = 725, scal = 350))
loblolly_nl <- nlmer(
  height ~ SSasymp(age, Asym, R0, lrc) ~ Asym | Seed,
  Loblolly, start = c(Asym = 100, R0 = -8, lrc = -3))
soybean_subset <- subset(Soybean, Year == 1988 & Variety == "F")
soybean_nl <- nlmer(
  weight ~ SSlogis(Time, Asym, xmid, scal) ~ Asym | Plot,
  soybean_subset, start = c(Asym = 20, xmid = 55, scal = 10))

vc3 <- function(fit, group) {
  matrix <- as.matrix(VarCorr(fit)[[group]])
  c(matrix[1, 1], matrix[1, 2], matrix[2, 2])
}
vc1 <- function(fit, group) as.numeric(as.matrix(VarCorr(fit)[[group]])[1, 1])

results <- rbind(
  row("sleepstudy-correlated-reml", "Linear", "REML", sleep_corr_reml,
      vc3(sleep_corr_reml, "Subject")),
  row("sleepstudy-correlated-ml", "Linear", "ML", sleep_corr_ml,
      vc3(sleep_corr_ml, "Subject")),
  row("sleepstudy-random-intercept", "Linear", "REML", sleep_ri_reml,
      vc1(sleep_ri_reml, "Subject")),
  row("sleepstudy-independent-effects", "Linear", "REML", sleep_independent,
      c(vc1(sleep_independent, "Subject"), NA_real_, NA_real_,
        vc1(sleep_independent, "Subject.1"))),
  row("orthodont-correlated", "Linear", "REML", orthodont_corr,
      vc3(orthodont_corr, "Subject")),
  row("rail-random-intercept", "Linear", "REML", rail_ri,
      vc1(rail_ri, "Rail")),
  row("dyestuff-random-intercept-ml", "Linear", "ML", dyestuff_ml,
      vc1(dyestuff_ml, "Batch")),
  row("penicillin-crossed", "Linear", "REML", penicillin_crossed,
      c(vc1(penicillin_crossed, "plate"), NA_real_, NA_real_,
        vc1(penicillin_crossed, "sample"))),
  row("pastes-nested", "Linear", "REML", pastes_nested,
      c(vc1(pastes_nested, "batch"), NA_real_, NA_real_,
        vc1(pastes_nested, "batch:cask"))),
  row("orange-logistic", "Nonlinear", "ML", orange_nl,
      vc1(orange_nl, "Tree")),
  row("loblolly-asymptotic", "Nonlinear", "ML", loblolly_nl,
      vc1(loblolly_nl, "Seed")),
  row("soybean-logistic", "Nonlinear", "ML", soybean_nl,
      vc1(soybean_nl, "Plot"))
)

write.csv(results, file.path(script_dir, "r-reference-results.csv"), row.names = FALSE)
write.csv(sleepstudy[, c("Days", "Subject", "Reaction")],
          file.path(data_dir, "sleepstudy.csv"), row.names = FALSE)
write.csv(as.data.frame(Orthodont)[, c("age", "Subject", "distance")],
          file.path(data_dir, "orthodont.csv"), row.names = FALSE)
write.csv(as.data.frame(Rail)[, c("Rail", "travel")],
          file.path(data_dir, "rail.csv"), row.names = FALSE)
write.csv(Dyestuff[, c("Batch", "Yield")],
          file.path(data_dir, "dyestuff.csv"), row.names = FALSE)
write.csv(Penicillin[, c("plate", "sample", "diameter")],
          file.path(data_dir, "penicillin.csv"), row.names = FALSE)
write.csv(Pastes[, c("batch", "cask", "strength")],
          file.path(data_dir, "pastes.csv"), row.names = FALSE)
write.csv(as.data.frame(Orange)[, c("age", "Tree", "circumference")],
          file.path(data_dir, "orange.csv"), row.names = FALSE)
write.csv(as.data.frame(Loblolly)[, c("age", "Seed", "height")],
          file.path(data_dir, "loblolly.csv"), row.names = FALSE)
write.csv(as.data.frame(soybean_subset)[, c("Time", "Plot", "weight")],
          file.path(data_dir, "soybean-1988-F.csv"), row.names = FALSE)

print(results, digits = 10, row.names = FALSE)
