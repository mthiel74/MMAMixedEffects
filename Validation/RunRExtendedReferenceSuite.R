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
suppressPackageStartupMessages(library(lmerTest))
suppressPackageStartupMessages(library(pbkrtest))
suppressPackageStartupMessages(library(glmmTMB))

rows <- list()
emit <- function(example, quantity, name, value, method = "") {
  rows[[length(rows) + 1L]] <<- data.frame(
    Example = example, Quantity = quantity, Name = name,
    Value = as.numeric(value), Method = method, stringsAsFactors = FALSE)
}
emit_fixed <- function(example, fit, method = "") {
  values <- lme4::fixef(fit)
  for (name in names(values)) emit(example, "FixedEffect", name, values[[name]], method)
}

## Binomial GLMM: the canonical lme4 cbpp example, both Laplace and AGHQ.
cbpp_laplace <- glmer(cbind(incidence, size - incidence) ~ period + (1 | herd),
  data = cbpp, family = binomial, nAGQ = 1)
cbpp_aghq <- update(cbpp_laplace, nAGQ = 9)
emit_fixed("cbpp-binomial-laplace", cbpp_laplace, "Laplace")
emit("cbpp-binomial-laplace", "RandomVariance", "herd",
     as.numeric(VarCorr(cbpp_laplace)$herd[1, 1]), "Laplace")
emit("cbpp-binomial-laplace", "LogLikelihood", "logLik",
     logLik(cbpp_laplace), "Laplace")
emit_fixed("cbpp-binomial-aghq9", cbpp_aghq, "AGHQ9")
emit("cbpp-binomial-aghq9", "RandomVariance", "herd",
     as.numeric(VarCorr(cbpp_aghq)$herd[1, 1]), "AGHQ9")
emit("cbpp-binomial-aghq9", "LogLikelihood", "logLik", logLik(cbpp_aghq), "AGHQ9")
write.csv(cbpp[, c("period", "herd", "incidence", "size")],
          file.path(data_dir, "cbpp.csv"), row.names = FALSE)

## Poisson rates with exposure offsets.
set.seed(20260801)
poisson_data <- expand.grid(group = factor(seq_len(30)), visit = seq_len(8))
poisson_data$x <- scale(poisson_data$visit, center = TRUE, scale = FALSE)[, 1] / 4
poisson_data$exposure <- rep(c(.5, 1, 1.5, 2), length.out = nrow(poisson_data))
poisson_u <- rnorm(30, 0, .45)
poisson_data$count <- rpois(nrow(poisson_data), poisson_data$exposure *
  exp(.25 + .55 * poisson_data$x + poisson_u[as.integer(poisson_data$group)]))
poisson_fit <- glmer(count ~ x + offset(log(exposure)) + (1 | group),
  data = poisson_data, family = poisson, nAGQ = 9)
emit_fixed("poisson-exposure-aghq9", poisson_fit, "AGHQ9")
emit("poisson-exposure-aghq9", "RandomVariance", "group",
     as.numeric(VarCorr(poisson_fit)$group[1, 1]), "AGHQ9")
emit("poisson-exposure-aghq9", "LogLikelihood", "logLik", logLik(poisson_fit), "AGHQ9")
write.csv(poisson_data, file.path(data_dir, "poisson-offset.csv"), row.names = FALSE)

## Gamma GLMM and negative-binomial/zero-inflated count GLMMs via glmmTMB.
set.seed(20260802)
continuous_data <- expand.grid(group = factor(seq_len(36)), visit = seq_len(7))
continuous_data$x <- (continuous_data$visit - 4) / 3
gamma_u <- rnorm(36, 0, .3)
gamma_mu <- exp(.7 + .35 * continuous_data$x +
  gamma_u[as.integer(continuous_data$group)])
continuous_data$response <- rgamma(nrow(continuous_data), shape = 5,
                                   scale = gamma_mu / 5)
gamma_fit <- glmmTMB(response ~ x + (1 | group), data = continuous_data,
                    family = Gamma(link = "log"))
for (name in names(fixef(gamma_fit)$cond))
  emit("gamma-log-glmm", "FixedEffect", name, fixef(gamma_fit)$cond[[name]], "Laplace")
emit("gamma-log-glmm", "RandomVariance", "group",
     as.numeric(VarCorr(gamma_fit)$cond$group[1, 1]), "Laplace")
emit("gamma-log-glmm", "Dispersion", "sigma", sigma(gamma_fit), "Laplace")
emit("gamma-log-glmm", "LogLikelihood", "logLik", logLik(gamma_fit), "Laplace")
write.csv(continuous_data, file.path(data_dir, "gamma-glmm.csv"), row.names = FALSE)

set.seed(20260803)
count_data <- expand.grid(group = factor(seq_len(45)), visit = seq_len(8))
count_data$x <- (count_data$visit - 4.5) / 3.5
count_data$exposure <- rep(c(.75, 1, 1.25, 1.5), length.out = nrow(count_data))
count_u <- rnorm(45, 0, .5)
count_mu <- count_data$exposure * exp(.35 + .6 * count_data$x +
  count_u[as.integer(count_data$group)])
count_data$count <- rnbinom(nrow(count_data), mu = count_mu, size = 2.3)
extra_zero <- rbinom(nrow(count_data), 1, plogis(-1.35 + .2 * count_data$x)) == 1
count_data$count[extra_zero] <- 0
zinb_fit <- glmmTMB(count ~ x + offset(log(exposure)) + (1 | group),
  ziformula = ~x, data = count_data, family = nbinom2)
for (component in c("cond", "zi")) for (name in names(fixef(zinb_fit)[[component]]))
  emit("zero-inflated-nbinom2", paste0("FixedEffect-", component), name,
       fixef(zinb_fit)[[component]][[name]], "Laplace")
emit("zero-inflated-nbinom2", "RandomVariance", "group",
     as.numeric(VarCorr(zinb_fit)$cond$group[1, 1]), "Laplace")
emit("zero-inflated-nbinom2", "Dispersion", "theta", sigma(zinb_fit), "Laplace")
emit("zero-inflated-nbinom2", "LogLikelihood", "logLik", logLik(zinb_fit), "Laplace")
write.csv(count_data, file.path(data_dir, "zero-inflated-nbinom2.csv"), row.names = FALSE)

## Residual correlation and heteroscedasticity via nlme.
orthodont_cs <- lme(distance ~ age, random = ~age | Subject,
  correlation = corCompSymm(form = ~1 | Subject), data = Orthodont,
  method = "REML")
for (name in names(fixef(orthodont_cs)))
  emit("orthodont-compound-symmetry", "FixedEffect", name,
       fixef(orthodont_cs)[[name]], "REML")
emit("orthodont-compound-symmetry", "ResidualCorrelation", "rho",
     coef(orthodont_cs$modelStruct$corStruct, unconstrained = FALSE), "REML")
emit("orthodont-compound-symmetry", "LogLikelihood", "logLik",
     logLik(orthodont_cs), "REML")

bodyweight_power <- lme(weight ~ Time * Diet, random = ~Time | Rat,
  weights = varPower(form = ~fitted(.)), data = BodyWeight, method = "REML")
for (name in names(fixef(bodyweight_power)))
  emit("bodyweight-varpower", "FixedEffect", name,
       fixef(bodyweight_power)[[name]], "REML")
emit("bodyweight-varpower", "VarianceFunction", "power",
     coef(bodyweight_power$modelStruct$varStruct, unconstrained = FALSE), "REML")
emit("bodyweight-varpower", "LogLikelihood", "logLik",
     logLik(bodyweight_power), "REML")
write.csv(as.data.frame(BodyWeight), file.path(data_dir, "bodyweight.csv"), row.names = FALSE)

## Identifiable direct cross-package variance-covariate comparison. Unlike
## fitted(.) above, Time is an observed covariate shared literally by both APIs.
bodyweight_time_power <- lme(weight ~ Time * Diet, random = ~Time | Rat,
  weights = varPower(form = ~Time), data = BodyWeight, method = "REML")
for (name in names(fixef(bodyweight_time_power)))
  emit("bodyweight-varpower-time", "FixedEffect", name,
       fixef(bodyweight_time_power)[[name]], "REML")
emit("bodyweight-varpower-time", "RandomVariance", "Rat",
     as.numeric(VarCorr(bodyweight_time_power)[1, "Variance"]), "REML")
emit("bodyweight-varpower-time", "VarianceFunction", "power",
     coef(bodyweight_time_power$modelStruct$varStruct, unconstrained = FALSE), "REML")
emit("bodyweight-varpower-time", "LogLikelihood", "logLik",
     logLik(bodyweight_time_power), "REML")

## Small-sample fixed-effect inference.
sleep_lmer_test <- lmerTest::lmer(Reaction ~ Days + (Days | Subject),
                                 data = sleepstudy, REML = TRUE)
sleep_summary <- coef(summary(sleep_lmer_test))
emit("sleepstudy-satterthwaite", "DegreesOfFreedom", "Days",
     sleep_summary["Days", "df"], "Satterthwaite")
emit("sleepstudy-satterthwaite", "Statistic", "Days",
     sleep_summary["Days", "t value"], "Satterthwaite")
emit("sleepstudy-satterthwaite", "PValue", "Days",
     sleep_summary["Days", "Pr(>|t|)"], "Satterthwaite")

sleep_full <- lmer(Reaction ~ Days + (Days | Subject), sleepstudy, REML = TRUE)
sleep_reduced <- lmer(Reaction ~ 1 + (Days | Subject), sleepstudy, REML = TRUE)
sleep_kr <- KRmodcomp(sleep_full, sleep_reduced)$stats
emit("sleepstudy-kenward-roger", "NumeratorDegreesOfFreedom", "Days",
     sleep_kr$ndf, "KenwardRoger")
emit("sleepstudy-kenward-roger", "DegreesOfFreedom", "Days",
     sleep_kr$ddf, "KenwardRoger")
emit("sleepstudy-kenward-roger", "Statistic", "Days", sleep_kr$Fstat,
     "KenwardRoger")
emit("sleepstudy-kenward-roger", "PValue", "Days", sleep_kr$p.value,
     "KenwardRoger")
emit("sleepstudy-kenward-roger", "FScaling", "Days", sleep_kr$F.scaling,
     "KenwardRoger")

results <- do.call(rbind, rows)
write.csv(results, file.path(script_dir, "r-extended-results.csv"), row.names = FALSE)

metadata <- data.frame(
  Runtime = R.version.string,
  lme4 = as.character(packageVersion("lme4")),
  nlme = as.character(packageVersion("nlme")),
  lmerTest = as.character(packageVersion("lmerTest")),
  pbkrtest = as.character(packageVersion("pbkrtest")),
  glmmTMB = as.character(packageVersion("glmmTMB")),
  ResultRows = nrow(results),
  TimestampUTC = format(Sys.time(), tz = "UTC", usetz = TRUE),
  stringsAsFactors = FALSE)
write.csv(metadata, file.path(script_dir, "r-extended-metadata.csv"), row.names = FALSE)
print(results, digits = 10, row.names = FALSE)
print(metadata, row.names = FALSE)
