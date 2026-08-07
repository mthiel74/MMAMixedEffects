args <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
file_arg <- gsub("~\\+~", " ", file_arg)
validation_dir <- dirname(normalizePath(file_arg))
package_root <- dirname(validation_dir)
local_lib <- normalizePath(file.path(package_root, "..", "Rlib"),
                           mustWork = FALSE)
if (dir.exists(local_lib)) .libPaths(c(local_lib, .libPaths()))

suppressPackageStartupMessages(library(lme4))
suppressPackageStartupMessages(library(lmerTest))

data_file <- file.path(validation_dir, "Data", "treatment-time-iid.csv")
data <- read.csv(data_file)
data_md5 <- unname(tools::md5sum(data_file))
fit <- lme4::lmer(response ~ time * treatment + (1 | patient), data,
                  REML = TRUE)
beta <- unname(lme4::fixef(fit))
covariance <- as.matrix(stats::vcov(fit))
variances <- as.data.frame(lme4::VarCorr(fit))
converged <- is.null(fit@optinfo$conv$lme4$messages)

normal_summary <- function(contrast) {
  estimate <- sum(contrast * beta)
  standard_error <- sqrt(as.numeric(t(contrast) %*% covariance %*% contrast))
  p_value <- 2 * stats::pnorm(-abs(estimate / standard_error))
  c(Estimate = estimate, SE = standard_error, PValue = p_value)
}

visits <- 0:5
visit_summaries <- lapply(visits, function(visit) {
  normal_summary(c(0, 0, 1, visit))
})
interaction <- normal_summary(c(0, 0, 0, 1))

result <- data.frame(
  Implementation = "R-lme4",
  ImplementationVersion = as.character(utils::packageVersion("lme4")),
  RuntimeVersion = R.version.string,
  Method = "REML", DataMD5 = data_md5,
  FixedIntercept = beta[1], FixedTime = beta[2],
  FixedTreatment = beta[3], FixedTreatmentTime = beta[4],
  stringsAsFactors = FALSE
)
for (i in 1:4) for (j in 1:4) {
  result[[paste0("FixedCovariance", i, j)]] <- covariance[i, j]
}
result$InteractionSE <- interaction[["SE"]]
result$InteractionLowerNormal <- beta[4] - 1.96 * interaction[["SE"]]
result$InteractionUpperNormal <- beta[4] + 1.96 * interaction[["SE"]]
result$InteractionPValueNormal <- interaction[["PValue"]]
for (index in seq_along(visits)) {
  visit <- visits[index]
  result[[paste0("Visit", visit, "Contrast")]] <-
    visit_summaries[[index]][["Estimate"]]
  result[[paste0("Visit", visit, "SE")]] <-
    visit_summaries[[index]][["SE"]]
}
result$RandomInterceptVariance <-
  variances$vcov[variances$grp == "patient"][1]
result$ResidualVariance <- sigma(fit)^2
result$LogLikelihood <- as.numeric(stats::logLik(fit))
result$FinalVisitContrast <- visit_summaries[[6]][["Estimate"]]
result$FinalVisitSE <- visit_summaries[[6]][["SE"]]
result$FinalVisitPValue <- visit_summaries[[6]][["PValue"]]
result$Converged <- converged

utils::write.csv(result, file.path(validation_dir, "treatment-time-r.csv"),
                 row.names = FALSE)

data$centeredTime <- data$time - 5
inference_fit <- lmerTest::lmer(
  response ~ centeredTime * treatment + (1 | patient), data,
  REML = TRUE)
inference_rows <- list()
for (method in c("Satterthwaite", "Kenward-Roger")) {
  coefficient_table <- summary(inference_fit, ddf = method)$coefficients
  for (specification in list(
      list(name = "FinalVisit", coefficient = "treatment"),
      list(name = "Interaction", coefficient = "centeredTime:treatment"))) {
    row <- coefficient_table[specification$coefficient, ]
    standard_error <- unname(row[["Std. Error"]])
    degrees_freedom <- unname(row[["df"]])
    estimate <- unname(row[["Estimate"]])
    critical <- stats::qt(.975, degrees_freedom)
    inference_rows[[length(inference_rows) + 1]] <- data.frame(
      Method = gsub("-", "", method), Parameter = specification$name,
      Estimate = estimate, SE = standard_error, DF = degrees_freedom,
      PValue = unname(row[["Pr(>|t|)"]]),
      Lower = estimate - critical * standard_error,
      Upper = estimate + critical * standard_error,
      Converged = converged, stringsAsFactors = FALSE
    )
  }
}
inference_result <- do.call(rbind, inference_rows)
utils::write.csv(inference_result,
  file.path(validation_dir, "treatment-time-inference-r.csv"),
  row.names = FALSE)

metadata <- data.frame(
  R = R.version.string,
  lme4 = as.character(utils::packageVersion("lme4")),
  lmerTest = as.character(utils::packageVersion("lmerTest")),
  pbkrtest = as.character(utils::packageVersion("pbkrtest")),
  DataMD5 = data_md5,
  stringsAsFactors = FALSE
)
utils::write.csv(metadata,
  file.path(validation_dir, "treatment-time-r-metadata.csv"),
  row.names = FALSE)

print(result, digits = 12, row.names = FALSE)
print(inference_result, digits = 12, row.names = FALSE)
if (!converged) quit(status = 1)
