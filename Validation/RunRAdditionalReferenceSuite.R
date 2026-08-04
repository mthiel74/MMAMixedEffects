args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
file_arg <- gsub("~\\+~", " ", file_arg)
script_dir <- dirname(normalizePath(file_arg))
package_root <- dirname(script_dir)
data_dir <- file.path(script_dir, "AdditionalData")
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

local_lib <- normalizePath(file.path(package_root, "..", "Rlib"), mustWork = FALSE)
if (dir.exists(local_lib)) .libPaths(c(local_lib, .libPaths()))
suppressPackageStartupMessages(library(lme4))
suppressPackageStartupMessages(library(nlme))
suppressPackageStartupMessages(library(glmmTMB))
suppressPackageStartupMessages(library(GLMMadaptive))
suppressPackageStartupMessages(library(geepack))

rows <- list()
add <- function(example, class, method, quantity, name, value, observations) {
  rows[[length(rows) + 1L]] <<- data.frame(
    Example = example, ModelClass = class, Method = method,
    Observations = observations, Quantity = quantity, Name = name,
    Value = as.numeric(value), stringsAsFactors = FALSE)
}
add_fixed <- function(example, class, method, values, observations) {
  nms <- names(values)
  if (is.null(nms)) nms <- paste0("beta", seq_along(values))
  for (i in seq_along(values))
    add(example, class, method, "FixedEffect", nms[i], values[i], observations)
}
add_fit_stats <- function(example, class, method, fit, observations) {
  add(example, class, method, "LogLikelihood", "logLik", logLik(fit), observations)
  add(example, class, method, "AIC", "AIC", AIC(fit), observations)
  add(example, class, method, "BIC", "BIC", BIC(fit), observations)
}
add_matrix <- function(example, class, method, matrix, prefix, observations) {
  matrix <- as.matrix(matrix)
  for (i in seq_len(nrow(matrix))) for (j in seq_len(ncol(matrix)))
    add(example, class, method, "RandomCovariance",
        paste0(prefix, "[", i, ",", j, "]"), matrix[i, j], observations)
}
add_fitted <- function(example, class, method, fit, observations, level = 1) {
  values <- tryCatch(fitted(fit, level = level), error = function(e) fitted(fit))
  values <- head(as.numeric(values), 5)
  for (i in seq_along(values))
    add(example, class, method, "FittedResponse", paste0("row", i), values[i], observations)
}
export_data <- function(name, frame) {
  write.csv(frame, file.path(data_dir, paste0(name, ".csv")), row.names = FALSE)
}

## -------------------------------------------------------------------------
## Six additional Gaussian linear mixed models from nlme/statsmodels docs.

options(contrasts = c("contr.treatment", "contr.poly"))

machines_fit <- lme(score ~ Machine, data = Machines, random = ~ 1 | Worker,
                    method = "REML")
n <- nobs(machines_fit)
add_fixed("machines-worker-block", "GaussianLinear", "REML", fixef(machines_fit), n)
add("machines-worker-block", "GaussianLinear", "REML", "RandomVariance",
    "Worker", as.numeric(VarCorr(machines_fit)[1, "Variance"]), n)
add("machines-worker-block", "GaussianLinear", "REML", "ResidualVariance",
    "Residual", sigma(machines_fit)^2, n)
add_fit_stats("machines-worker-block", "GaussianLinear", "REML", machines_fit, n)
export_data("machines", data.frame(worker = as.character(Machines$Worker),
                                   machine = as.character(Machines$Machine),
                                   score = Machines$score))

oats_fit <- lme(yield ~ nitro, data = Oats, random = ~ 1 | Block / Variety,
                method = "REML")
n <- nobs(oats_fit)
add_fixed("oats-split-plot", "GaussianLinear", "REML", fixef(oats_fit), n)
oats_vc <- VarCorr(oats_fit)
add("oats-split-plot", "GaussianLinear", "REML", "RandomVariance", "Block",
    as.numeric(oats_vc[2, "Variance"]), n)
add("oats-split-plot", "GaussianLinear", "REML", "RandomVariance", "Block:Variety",
    as.numeric(oats_vc[4, "Variance"]), n)
add("oats-split-plot", "GaussianLinear", "REML", "ResidualVariance", "Residual",
    sigma(oats_fit)^2, n)
add_fit_stats("oats-split-plot", "GaussianLinear", "REML", oats_fit, n)
export_data("oats", data.frame(block = as.character(Oats$Block),
                               variety = as.character(Oats$Variety),
                               nitro = Oats$nitro, yield = Oats$yield))

pixel_fit <- lme(pixel ~ day + I(day^2), data = Pixel,
                 random = list(Dog = ~ day, Side = ~ 1), method = "REML")
n <- nobs(pixel_fit)
add_fixed("pixel-nested-slopes", "GaussianLinear", "REML", fixef(pixel_fit), n)
add_matrix("pixel-nested-slopes", "GaussianLinear", "REML",
           as.matrix(pixel_fit$modelStruct$reStruct$Dog) * sigma(pixel_fit)^2,
           "Dog", n)
add("pixel-nested-slopes", "GaussianLinear", "REML", "RandomVariance", "Dog:Side",
    as.numeric(as.matrix(pixel_fit$modelStruct$reStruct$Side)[1, 1]) * sigma(pixel_fit)^2, n)
add("pixel-nested-slopes", "GaussianLinear", "REML", "ResidualVariance", "Residual",
    sigma(pixel_fit)^2, n)
add_fit_stats("pixel-nested-slopes", "GaussianLinear", "REML", pixel_fit, n)
export_data("pixel", data.frame(dog = as.character(Pixel$Dog),
                                side = as.character(Pixel$Side), day = Pixel$day,
                                pixel = Pixel$pixel))

ovary_data <- transform(as.data.frame(Ovary),
                        sine = sin(2 * pi * Time), cosine = cos(2 * pi * Time),
                        occasion = ave(Time, Mare, FUN = seq_along))
ovary_fit <- lme(follicles ~ sine + cosine, data = ovary_data,
                 random = list(Mare = pdDiag(~ sine)),
                 correlation = corAR1(form = ~ occasion | Mare), method = "REML")
n <- nobs(ovary_fit)
add_fixed("ovary-ar1", "GaussianLinear", "REML", fixef(ovary_fit), n)
ovary_g <- as.matrix(ovary_fit$modelStruct$reStruct[[1]]) * sigma(ovary_fit)^2
add_matrix("ovary-ar1", "GaussianLinear", "REML", ovary_g, "Mare", n)
add("ovary-ar1", "GaussianLinear", "REML", "ResidualVariance", "Residual",
    sigma(ovary_fit)^2, n)
add("ovary-ar1", "GaussianLinear", "REML", "ResidualCorrelation", "AR1.Phi",
    coef(ovary_fit$modelStruct$corStruct, unconstrained = FALSE)[1], n)
add_fit_stats("ovary-ar1", "GaussianLinear", "REML", ovary_fit, n)
export_data("ovary", ovary_data[, c("Mare", "Time", "occasion", "sine", "cosine", "follicles")])

wafer_fit <- lme(current ~ voltage + I(voltage^2), data = Wafer,
                 random = list(Wafer = pdDiag(~ voltage + I(voltage^2)),
                               Site = pdDiag(~ voltage + I(voltage^2))),
                 method = "REML", control = lmeControl(maxIter = 200, msMaxIter = 300))
n <- nobs(wafer_fit)
add_fixed("wafer-deep-nesting", "GaussianLinear", "REML", fixef(wafer_fit), n)
add_matrix("wafer-deep-nesting", "GaussianLinear", "REML",
           as.matrix(wafer_fit$modelStruct$reStruct$Wafer) * sigma(wafer_fit)^2,
           "Wafer", n)
add_matrix("wafer-deep-nesting", "GaussianLinear", "REML",
           as.matrix(wafer_fit$modelStruct$reStruct$Site) * sigma(wafer_fit)^2,
           "Wafer:Site", n)
add("wafer-deep-nesting", "GaussianLinear", "REML", "ResidualVariance", "Residual",
    sigma(wafer_fit)^2, n)
add_fit_stats("wafer-deep-nesting", "GaussianLinear", "REML", wafer_fit, n)
export_data("wafer", data.frame(wafer = as.character(Wafer$Wafer),
                                site = as.character(Wafer$Site), voltage = Wafer$voltage,
                                current = Wafer$current))

dietox_fit <- lme(Weight ~ Time, data = dietox, random = ~ Time | Pig,
                  method = "REML", control = lmeControl(maxIter = 200, msMaxIter = 300))
n <- nobs(dietox_fit)
add_fixed("dietox-pig-growth", "GaussianLinear", "REML", fixef(dietox_fit), n)
add_matrix("dietox-pig-growth", "GaussianLinear", "REML",
           as.matrix(dietox_fit$modelStruct$reStruct[[1]]) * sigma(dietox_fit)^2,
           "Pig", n)
add("dietox-pig-growth", "GaussianLinear", "REML", "ResidualVariance", "Residual",
    sigma(dietox_fit)^2, n)
add_fit_stats("dietox-pig-growth", "GaussianLinear", "REML", dietox_fit, n)
export_data("dietox", data.frame(pig = as.character(dietox$Pig), time = dietox$Time,
                                 weight = dietox$Weight))

## -------------------------------------------------------------------------
## Six additional generalized mixed models from lme4/GLMMadaptive/glmmTMB.

cbpp_extra <- transform(cbpp, obs = factor(seq_len(nrow(cbpp))))
cbpp_prob <- glmer(incidence / size ~ period + (1 | herd), weights = size,
                   family = binomial, data = cbpp_extra)
n <- nobs(cbpp_prob)
add_fixed("cbpp-proportion-weights", "Generalized", "Laplace", fixef(cbpp_prob), n)
add("cbpp-proportion-weights", "Generalized", "Laplace", "RandomVariance", "herd",
    as.numeric(VarCorr(cbpp_prob)$herd[1, 1]), n)
add_fit_stats("cbpp-proportion-weights", "Generalized", "Laplace", cbpp_prob, n)

cbpp_olre <- glmer(cbind(incidence, size - incidence) ~ period + (1 | herd) + (1 | obs),
                   family = binomial, data = cbpp_extra)
n <- nobs(cbpp_olre)
add_fixed("cbpp-observation-overdispersion", "Generalized", "Laplace", fixef(cbpp_olre), n)
add("cbpp-observation-overdispersion", "Generalized", "Laplace", "RandomVariance", "herd",
    as.numeric(VarCorr(cbpp_olre)$herd[1, 1]), n)
add("cbpp-observation-overdispersion", "Generalized", "Laplace", "RandomVariance", "obs",
    as.numeric(VarCorr(cbpp_olre)$obs[1, 1]), n)
add_fit_stats("cbpp-observation-overdispersion", "Generalized", "Laplace", cbpp_olre, n)
export_data("cbpp-extra", data.frame(period = as.integer(cbpp_extra$period),
                                     herd = as.character(cbpp_extra$herd),
                                     obs = as.character(cbpp_extra$obs),
                                     size = cbpp_extra$size,
                                     incidence = cbpp_extra$incidence))

set.seed(1234)
## The official vignette generator uses 100 subjects x 8 visits. The release
## fixture keeps the seed, equations, factor balance, and model but uses
## 30 x 6 so an independent AGHQ check remains practical in continuous tests.
n_subjects <- 30; K <- 6; t_max <- 15
binary_df <- data.frame(
  id = rep(seq_len(n_subjects), each = K),
  time = c(replicate(n_subjects, c(0, sort(runif(K - 1, 0, t_max))))),
  sex = rep(gl(2, n_subjects / 2, labels = c("male", "female")), each = K))
X <- model.matrix(~ sex * time, data = binary_df)
Z <- model.matrix(~ time, data = binary_df)
betas <- c(-2.13, -0.25, 0.24, -0.05)
b <- cbind(rnorm(n_subjects, sd = sqrt(.48)), rnorm(n_subjects, sd = sqrt(.1)))
eta_y <- drop(X %*% betas + rowSums(Z * b[binary_df$id, ]))
binary_df$y <- rbinom(n_subjects * K, 1, plogis(eta_y))
binary_fit <- glmer(y ~ sex * time + (1 | id), data = binary_df,
                    family = binomial(), nAGQ = 5)
n <- nrow(binary_df)
add_fixed("glmmadaptive-binary", "Generalized", "AGHQ5", fixef(binary_fit), n)
add("glmmadaptive-binary", "Generalized", "AGHQ5", "RandomVariance", "id",
    as.numeric(VarCorr(binary_fit)$id[1, 1]), n)
add_fit_stats("glmmadaptive-binary", "Generalized", "AGHQ5", binary_fit, n)
export_data("glmmadaptive-binary", data.frame(id = binary_df$id,
                                              time = binary_df$time,
                                              female = as.integer(binary_df$sex == "female"),
                                              y = binary_df$y))

set.seed(1234)
poisson_df <- data.frame(
  id = rep(seq_len(n_subjects), each = K),
  time = c(replicate(n_subjects, c(0, sort(runif(K - 1, 0, t_max))))),
  sex = rep(gl(2, n_subjects / 2, labels = c("male", "female")), each = K))
X <- model.matrix(~ sex * time, data = poisson_df)
betas <- c(2.13, -0.25, 0.24, -0.05)
b <- rnorm(n_subjects, sd = sqrt(.48))
eta_y <- drop(X %*% betas + b[poisson_df$id])
poisson_df$y <- rpois(n_subjects * K, exp(eta_y))
poisson_fit <- glmer(y ~ sex * time + (1 | id), data = poisson_df,
                     family = poisson(), nAGQ = 5)
n <- nrow(poisson_df)
add_fixed("glmmadaptive-poisson", "Generalized", "AGHQ5", fixef(poisson_fit), n)
add("glmmadaptive-poisson", "Generalized", "AGHQ5", "RandomVariance", "id",
    as.numeric(VarCorr(poisson_fit)$id[1, 1]), n)
add_fit_stats("glmmadaptive-poisson", "Generalized", "AGHQ5", poisson_fit, n)
export_data("glmmadaptive-poisson", data.frame(id = poisson_df$id,
                                               time = poisson_df$time,
                                               female = as.integer(poisson_df$sex == "female"),
                                               y = poisson_df$y))

salamanders_fit <- glmmTMB(count ~ mined + (1 | site), family = nbinom2,
                           data = Salamanders)
n <- nobs(salamanders_fit)
add_fixed("salamanders-nb2", "Generalized", "Laplace",
          fixef(salamanders_fit)$cond, n)
add("salamanders-nb2", "Generalized", "Laplace", "RandomVariance", "site",
    as.numeric(VarCorr(salamanders_fit)$cond$site[1, 1]), n)
add("salamanders-nb2", "Generalized", "Laplace", "Dispersion", "NB2",
    sigma(salamanders_fit), n)
add_fit_stats("salamanders-nb2", "Generalized", "Laplace", salamanders_fit, n)
export_data("salamanders", data.frame(
  minedno = as.integer(Salamanders$mined == "no"),
  site = as.character(Salamanders$site), count = Salamanders$count))

salamanders_poisson <- glmmTMB(count ~ mined + (1 | site), family = poisson,
                               data = Salamanders)
n <- nobs(salamanders_poisson)
add_fixed("salamanders-poisson", "Generalized", "Laplace",
          fixef(salamanders_poisson)$cond, n)
add("salamanders-poisson", "Generalized", "Laplace", "RandomVariance", "site",
    as.numeric(VarCorr(salamanders_poisson)$cond$site[1, 1]), n)
add_fit_stats("salamanders-poisson", "Generalized", "Laplace",
              salamanders_poisson, n)

## -------------------------------------------------------------------------
## Six genuinely additional nonlinear mixed models from nlme/base-R docs.

co2_fit <- nlme(uptake ~ SSasympOff(conc, Asym, lrc, c0), data = CO2,
                fixed = Asym + lrc + c0 ~ 1, random = Asym ~ 1 | Plant,
                start = c(Asym = 30, lrc = -4.5, c0 = 52))
n <- nobs(co2_fit)
add_fixed("co2-asymptotic-uptake", "Nonlinear", "PNLS", fixef(co2_fit), n)
add("co2-asymptotic-uptake", "Nonlinear", "PNLS", "RandomVariance", "Plant.Asym",
    as.numeric(VarCorr(co2_fit)[1, "Variance"]), n)
add("co2-asymptotic-uptake", "Nonlinear", "PNLS", "ResidualVariance", "Residual",
    sigma(co2_fit)^2, n)
add_fit_stats("co2-asymptotic-uptake", "Nonlinear", "PNLS", co2_fit, n)
add_fitted("co2-asymptotic-uptake", "Nonlinear", "PNLS", co2_fit, n)
export_data("co2", data.frame(plant = as.character(CO2$Plant), conc = CO2$conc,
                               uptake = CO2$uptake))

indometh_fit <- nlme(conc ~ SSbiexp(time, A1, lrc1, A2, lrc2), data = Indometh,
                     fixed = A1 + lrc1 + A2 + lrc2 ~ 1,
                     random = A1 + A2 ~ 1 | Subject,
                     start = c(A1 = 3, lrc1 = 1, A2 = .6, lrc2 = -1.3),
                     control = nlmeControl(maxIter = 200, pnlsMaxIter = 30))
n <- nobs(indometh_fit)
add_fixed("indometh-biexponential", "Nonlinear", "PNLS", fixef(indometh_fit), n)
add_matrix("indometh-biexponential", "Nonlinear", "PNLS",
           as.matrix(indometh_fit$modelStruct$reStruct[[1]]) * sigma(indometh_fit)^2,
           "Subject", n)
add("indometh-biexponential", "Nonlinear", "PNLS", "ResidualVariance", "Residual",
    sigma(indometh_fit)^2, n)
add_fit_stats("indometh-biexponential", "Nonlinear", "PNLS", indometh_fit, n)
add_fitted("indometh-biexponential", "Nonlinear", "PNLS", indometh_fit, n)
export_data("indometh", data.frame(subject = as.character(Indometh$Subject),
                                   time = Indometh$time, conc = Indometh$conc))

muscle_fit <- nlme(length ~ SSmicmen(conc, Vm, K), data = Muscle,
                   fixed = Vm + K ~ 1, random = Vm ~ 1 | Strip,
                   start = c(Vm = 37, K = 1.75),
                   control = nlmeControl(maxIter = 200, pnlsMaxIter = 30))
n <- nobs(muscle_fit)
add_fixed("muscle-michaelis-menten", "Nonlinear", "PNLS", fixef(muscle_fit), n)
add("muscle-michaelis-menten", "Nonlinear", "PNLS", "RandomVariance", "Strip.Vm",
    as.numeric(VarCorr(muscle_fit)[1, "Variance"]), n)
add("muscle-michaelis-menten", "Nonlinear", "PNLS", "ResidualVariance", "Residual",
    sigma(muscle_fit)^2, n)
add_fit_stats("muscle-michaelis-menten", "Nonlinear", "PNLS", muscle_fit, n)
add_fitted("muscle-michaelis-menten", "Nonlinear", "PNLS", muscle_fit, n)
export_data("muscle", data.frame(strip = as.character(Muscle$Strip), conc = Muscle$conc,
                                 length = Muscle$length))

theoph_fit <- nlme(conc ~ SSfol(Dose, Time, lKe, lKa, lCl), data = Theoph,
                   fixed = lKe + lKa + lCl ~ 1, random = lKa + lCl ~ 1 | Subject,
                   start = c(lKe = -2.5, lKa = .5, lCl = -3),
                   control = nlmeControl(maxIter = 200, pnlsMaxIter = 40))
n <- nobs(theoph_fit)
add_fixed("theoph-oral-pk", "Nonlinear", "PNLS", fixef(theoph_fit), n)
add_matrix("theoph-oral-pk", "Nonlinear", "PNLS",
           as.matrix(theoph_fit$modelStruct$reStruct[[1]]) * sigma(theoph_fit)^2,
           "Subject", n)
add("theoph-oral-pk", "Nonlinear", "PNLS", "ResidualVariance", "Residual",
    sigma(theoph_fit)^2, n)
add_fit_stats("theoph-oral-pk", "Nonlinear", "PNLS", theoph_fit, n)
add_fitted("theoph-oral-pk", "Nonlinear", "PNLS", theoph_fit, n)
export_data("theoph", data.frame(subject = as.character(Theoph$Subject), Dose = Theoph$Dose,
                                 Time = Theoph$Time, conc = Theoph$conc))

dnase_fit <- nlme(density ~ SSlogis(conc, Asym, xmid, scal), data = DNase,
                  fixed = Asym + xmid + scal ~ 1, random = Asym ~ 1 | Run,
                  start = c(Asym = 2.3, xmid = 1.5, scal = .5),
                  control = nlmeControl(maxIter = 200, pnlsMaxIter = 30))
n <- nobs(dnase_fit)
add_fixed("dnase-logistic-boundary", "Nonlinear", "PNLS", fixef(dnase_fit), n)
add("dnase-logistic-boundary", "Nonlinear", "PNLS", "RandomVariance", "Run.Asym",
    as.numeric(VarCorr(dnase_fit)[1, "Variance"]), n)
add("dnase-logistic-boundary", "Nonlinear", "PNLS", "ResidualVariance", "Residual",
    sigma(dnase_fit)^2, n)
add_fit_stats("dnase-logistic-boundary", "Nonlinear", "PNLS", dnase_fit, n)
add_fitted("dnase-logistic-boundary", "Nonlinear", "PNLS", dnase_fit, n)
export_data("dnase", data.frame(run = as.character(DNase$Run), conc = DNase$conc,
                                density = DNase$density))

chick_fit <- nlme(weight ~ SSlogis(Time, Asym, xmid, scal), data = ChickWeight,
                  fixed = Asym + xmid + scal ~ 1, random = Asym ~ 1 | Chick,
                  start = c(Asym = 250, xmid = 12, scal = 4),
                  control = nlmeControl(maxIter = 200, pnlsMaxIter = 40))
n <- nobs(chick_fit)
add_fixed("chickweight-logistic-growth", "Nonlinear", "PNLS", fixef(chick_fit), n)
add("chickweight-logistic-growth", "Nonlinear", "PNLS", "RandomVariance", "Chick.Asym",
    as.numeric(VarCorr(chick_fit)[1, "Variance"]), n)
add("chickweight-logistic-growth", "Nonlinear", "PNLS", "ResidualVariance", "Residual",
    sigma(chick_fit)^2, n)
add_fit_stats("chickweight-logistic-growth", "Nonlinear", "PNLS", chick_fit, n)
add_fitted("chickweight-logistic-growth", "Nonlinear", "PNLS", chick_fit, n)
export_data("chickweight", data.frame(chick = as.character(ChickWeight$Chick),
                                      time = ChickWeight$Time,
                                      weight = ChickWeight$weight))

results <- do.call(rbind, rows)
write.csv(results, file.path(script_dir, "r-additional-reference-results.csv"),
          row.names = FALSE)
metadata <- data.frame(
  Runtime = R.version.string,
  lme4 = as.character(packageVersion("lme4")),
  nlme = as.character(packageVersion("nlme")),
  glmmTMB = as.character(packageVersion("glmmTMB")),
  GLMMadaptive = as.character(packageVersion("GLMMadaptive")),
  geepack = as.character(packageVersion("geepack")),
  Models = length(unique(results$Example)), Rows = nrow(results),
  TimestampUTC = format(Sys.time(), tz = "UTC", usetz = TRUE))
write.csv(metadata, file.path(script_dir, "r-additional-reference-metadata.csv"),
          row.names = FALSE)
print(metadata, row.names = FALSE)
print(aggregate(Value ~ ModelClass, data = transform(results, Value = 1), sum),
      row.names = FALSE)
