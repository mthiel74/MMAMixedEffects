args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
file_arg <- gsub("~\\+~", " ", file_arg)
validation_dir <- dirname(normalizePath(file_arg))
package_root <- dirname(validation_dir)
local_lib <- normalizePath(file.path(package_root, "..", "Rlib"),
                           mustWork = FALSE)
if (dir.exists(local_lib)) .libPaths(c(local_lib, .libPaths()))

suppressPackageStartupMessages(library(lme4))

data <- read.csv(file.path(validation_dir, "Data", "treatment-time-iid.csv"))
fit <- lmer(response ~ time * treatment + (1 | patient), data,
            REML = TRUE)
beta <- unname(fixef(fit))
covariance <- as.matrix(vcov(fit))
contrast <- c(0, 0, 1, 5)
estimate <- sum(contrast * beta)
standard_error <- sqrt(as.numeric(t(contrast) %*% covariance %*% contrast))
p_value <- 2 * pnorm(-abs(estimate / standard_error))
variances <- as.data.frame(VarCorr(fit))

result <- data.frame(
  Implementation = "R-lme4", Method = "REML",
  FixedIntercept = beta[1], FixedTime = beta[2],
  FixedTreatment = beta[3], FixedTreatmentTime = beta[4],
  RandomInterceptVariance = variances$vcov[variances$grp == "patient"][1],
  ResidualVariance = sigma(fit)^2,
  LogLikelihood = as.numeric(logLik(fit)),
  FinalVisitContrast = estimate, FinalVisitSE = standard_error,
  FinalVisitPValue = p_value, Converged = is.null(fit@optinfo$conv$lme4$messages)
)

write.csv(result, file.path(validation_dir, "treatment-time-r.csv"),
          row.names = FALSE)
print(result, digits = 12, row.names = FALSE)

