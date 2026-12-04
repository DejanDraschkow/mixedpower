library(mixedpower)

data <- lme4::sleepstudy
model <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = data)
codes <- as.numeric(data$Subject)
labels <- sprintf("participant-%02d", seq_len(nlevels(data$Subject)))
ids <- labels[codes]
factor_ids <- factor(ids, levels = c(rbind(paste0("unused-", labels), labels)))

recode_ids <- function(ids) {
  data$Subject <- ids
  mixedpower:::check_input(
    model, data, "Days", "Subject", 20, 1.96, 2, FALSE, FALSE
  )$Subject
}

stopifnot(
  identical(recode_ids(codes), codes),
  identical(recode_ids(ids), codes),
  identical(recode_ids(factor_ids), codes)
)
