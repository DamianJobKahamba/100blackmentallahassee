# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$model <- relevel(d$model, ref = "1-to-1")
d$school <- relevel(d$school, ref = "Elementary")
fit <- glm(completed_year ~ model + school + scale(gpa) + scale(sessions) + scale(years_in_program), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$completed_year == 1); n0 <- sum(d$completed_year == 0)
cat("AUC:", round((sum(r[d$completed_year == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
