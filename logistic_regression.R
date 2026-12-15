# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$funder <- relevel(d$funder, ref = "Federal")
d$sector <- relevel(d$sector, ref = "Health")
d$relationship <- relevel(d$relationship, ref = "New funder")
fit <- glm(awarded ~ funder + sector + relationship + scale(request_k) + scale(alignment), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$awarded == 1); n0 <- sum(d$awarded == 0)
cat("AUC:", round((sum(r[d$awarded == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
