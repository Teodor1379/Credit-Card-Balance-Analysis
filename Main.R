################################################################
#       1. Цел на изследването: настройки, данни, променливи
################################################################

PACKAGES = c("lmtest", "DescTools", "ggplot2", "gplots", "corrplot")

for (package in PACKAGES) {
    suppressPackageStartupMessages(library(package, character.only = TRUE))
}

DATA_FILE   = "Data/Data_000.csv"
FIGURES     = "Figures"
RESULTS     = c(csv = "Results/Results_001", json = "Results/Results_002")

ALPHA       = 0.05
DPI         = 150
WIDTH       = 10
BLUE        = rgb(0.27, 0.51, 0.71, 0.6)

dir.create(FIGURES, showWarnings = FALSE)
for (folder in RESULTS) dir.create(folder, showWarnings = FALSE, recursive = TRUE)

SAVE_PLOT <- function(name, height, layout, expr) {
    png(file.path(FIGURES, paste0(name, ".png")),
        width = WIDTH, height = height, units = "in", res = DPI)
    par(mfrow = layout)
    par(mar = c(4, 4, 2, 1), cex = 0.8)
    expr
    invisible(dev.off())
}

SAVE_TABLE <- function(table, name) {
    write.csv(table, file.path(RESULTS["csv"], paste0(name, ".csv")))
}

SAVE_VALUES <- function(values, name) {
    items <- paste0("    \"", names(values), "\": ", sapply(values, function(v) {
        if (is.character(v)) paste0("\"", v, "\"") else format(v, digits = 10)
    }))

    writeLines(c("{", paste(items, collapse = ",\n"), "}"),
               file.path(RESULTS["json"], paste0(name, ".json")))
}

SEED = 2024

set.seed(SEED)

clients <- read.csv(DATA_FILE)

cleaning <- list(rows       = nrow(clients),
                 columns    = ncol(clients),
                 missing    = sum(is.na(clients)),
                 duplicated = sum(duplicated(clients[-1])),
                 zero       = sum(clients$Balance == 0))

print(unlist(cleaning))
SAVE_VALUES(cleaning, "Results_001")

clients$Ethnicity <- factor(clients$Ethnicity)
clients$Student   <- factor(clients$Student, levels = c("No", "Yes"))

TARGET      = "Balance"
NUMERIC     = c("Income", "Limit", "Age")
CONTINUOUS  = c(TARGET, NUMERIC)
CATEGORICAL = "Ethnicity"



################################################################
#       2. Едномерен анализ
################################################################

center <- t(sapply(clients[CONTINUOUS], function(x) {
    c(Mean   = mean(x),     Median = median(x),
      Mode   = Mode(x)[1],  Min    = min(x),
      Q1     = unname(quantile(x, 0.25)),
      Q3     = unname(quantile(x, 0.75)),
      Max    = max(x))
}))

variation <- t(sapply(clients[CONTINUOUS], function(x) {
    c(Range  = max(x) - min(x),     Var = var(x),
      SD     = sd(x),               IQR = IQR(x),
      MAD    = mad(x))
}))

print(round(center, 3)); print(round(variation, 3))

SAVE_TABLE(center,    "Results_001")
SAVE_TABLE(variation, "Results_002")

SAVE_PLOT("Images_001", 7.6, c(3, 4), {
    for (v in CONTINUOUS) {
        x <- clients[[v]]

        plot(density(x), lwd = 2, col = "blue", main = v,
             xlab = "", ylab = "Плътност")
        abline(v = mean(x) + c(-3, 0, 3) * sd(x), lwd = 2,
               col = c("black", "red", "black"))
    }

    for (v in CONTINUOUS) {
        hist(clients[[v]], breaks = 30, col = "steelblue", border = "white",
             main = "", xlab = "", ylab = "Честота")
    }

    for (v in CONTINUOUS) {
        boxplot(clients[[v]], horizontal = TRUE, col = "palevioletred",
                xlab = v)
    }
})

normality <- t(sapply(clients[CONTINUOUS], function(x) {
    test <- shapiro.test(x)

    c(W = unname(test$statistic), p.value = test$p.value)
}))

print(normality)
SAVE_TABLE(normality, "Results_003")

categories <- data.frame(Count = as.vector(table(clients$Ethnicity)),
                         Share = as.vector(prop.table(table(clients$Ethnicity))),
                         row.names = levels(clients$Ethnicity))

print(categories)
SAVE_TABLE(categories, "Results_004")

SAVE_PLOT("Images_002", 2.4, c(1, 1), {
    par(mar = c(4, 10, 1, 1))
    barplot(sort(prop.table(table(clients$Ethnicity))), horiz = TRUE, las = 1,
            col = "steelblue", border = "white", xlim = c(0, 0.55),
            xlab = "Дял от клиентите")
})

GROUPS <- function(f) {
    result <- sapply(clients[CONTINUOUS], function(x) tapply(x, clients$Ethnicity, f))
    data.frame(Count = as.vector(table(clients$Ethnicity)), result)
}

groups.mean   <- GROUPS(mean)
groups.median <- GROUPS(median)
groups.sd     <- GROUPS(sd)
groups.mad    <- GROUPS(mad)

print(groups.mean); print(groups.median); print(groups.sd); print(groups.mad)

SAVE_TABLE(groups.mean,   "Results_005")
SAVE_TABLE(groups.median, "Results_006")
SAVE_TABLE(groups.sd,     "Results_007")
SAVE_TABLE(groups.mad,    "Results_008")



################################################################
#       3. Многомерен анализ
################################################################

SAVE_PLOT("Images_003", 3.8, c(1, 2), {
    boxplot(Balance ~ Ethnicity, data = clients, xlab = "",
            ylab = "Balance", col = "lightblue", main = "Boxplot")
    plotmeans(Balance ~ Ethnicity, data = clients, xlab = "",
              ylab = "Balance", n.label = FALSE, barcol = "red",
              main = "Средни с доверителни интервали")
})

violin <- ggplot(clients, aes(x = Ethnicity, y = Balance, fill = Ethnicity)) +
    geom_violin(trim = FALSE) + coord_flip() +
    stat_summary(fun = mean, geom = "point", color = "black") +
    labs(x = "", y = "Balance") +
    theme_grey(base_size = 10) + theme(legend.position = "none")

ggsave(file.path(FIGURES, "Images_004.png"), violin,
       width = WIDTH, height = 2.8, dpi = DPI)

correlations <- t(sapply(NUMERIC, function(v) {
    c(Pearson  = cor(clients[[v]], clients$Balance, method = "pearson"),
      Spearman = cor(clients[[v]], clients$Balance, method = "spearman"),
      Kendall  = cor(clients[[v]], clients$Balance, method = "kendall"))
}))

print(round(correlations, 4))
SAVE_TABLE(correlations, "Results_009")

SAVE_PLOT("Images_005", 3.8, c(1, 3), {
    for (v in NUMERIC) {
        plot(clients[[v]], clients$Balance, pch = 20, cex = 0.8, col = BLUE,
             xlab = v, ylab = "Balance", main = paste("Balance ~", v))
        abline(lm(clients$Balance ~ clients[[v]]), col = "forestgreen",
               lwd = 2, lty = 4)
        legend("topleft", bty = "n", cex = 0.85, legend = c(
            paste("Pearson:",  round(correlations[v, "Pearson"],  2)),
            paste("Spearman:", round(correlations[v, "Spearman"], 2)),
            paste("Kendall:",  round(correlations[v, "Kendall"],  2))))
    }
})

cor.matrix <- cor(clients[CONTINUOUS])

print(round(cor.matrix, 3))
SAVE_TABLE(cor.matrix, "Results_010")

SAVE_PLOT("Images_006", 4.2, c(1, 1), {
    corrplot(corr = cor.matrix, method = "circle", addCoef.col = "black",
             tl.col = "black", mar = c(0, 0, 0, 0))
})



################################################################
#       4. Проверка на хипотези
################################################################

MU = 500

checks <- c(sapply(split(clients$Balance, clients$Student),
                   function(x) shapiro.test(x)$p.value),
            sapply(split(clients$Balance, clients$Ethnicity),
                   function(x) shapiro.test(x)$p.value))

print(checks)
SAVE_TABLE(data.frame(Count   = c(table(clients$Student), table(clients$Ethnicity)),
                      p.value = checks), "Results_011")

H1 <- wilcox.test(x = clients$Balance, alternative = "two.sided", mu = MU)
H2 <- wilcox.test(Balance ~ Student, data = clients, alternative = "two.sided")
H3 <- kruskal.test(Balance ~ Ethnicity, data = clients)

print(H1); print(H2); print(H3)

N  = sum(clients$Balance != MU)
N1 = sum(clients$Student == "No")
N2 = sum(clients$Student == "Yes")

Z1 = sign(H1$statistic - N * (N + 1) / 4) * qnorm(H1$p.value / 2, lower.tail = FALSE)
Z2 = sign(H2$statistic - N1 * N2 / 2) * qnorm(H2$p.value / 2, lower.tail = FALSE)

hypotheses <- data.frame(
    Test      = c("Wilcoxon", "Wilcoxon", "Kruskal-Wallis"),
    Statistic = c(H1$statistic, H2$statistic, H3$statistic),
    p.value   = c(H1$p.value, H2$p.value, H3$p.value),
    row.names = c("H1", "H2", "H3"))

print(hypotheses)
SAVE_TABLE(hypotheses, "Results_012")

student.groups <- data.frame(
    Count  = as.vector(table(clients$Student)),
    Mean   = as.vector(tapply(clients$Balance, clients$Student, mean)),
    Median = as.vector(tapply(clients$Balance, clients$Student, median)),
    row.names = levels(clients$Student))

print(student.groups)
SAVE_TABLE(student.groups, "Results_013")

SAVE_VALUES(list(mu        = MU,
                 mean      = mean(clients$Balance),
                 median    = median(clients$Balance),
                 z1        = unname(Z1),
                 z2        = unname(Z2),
                 z.crit    = qnorm(1 - ALPHA / 2),
                 chi.df    = unname(H3$parameter),
                 chi.value = unname(H3$statistic),
                 chi.crit  = qchisq(1 - ALPHA, H3$parameter)), "Results_002")

INTERVAL <- function(test) {
    c(Estimate = unname(test$estimate),
      Lower    = test$conf.int[1],
      Upper    = test$conf.int[2])
}

I1 <- wilcox.test(x = clients$Balance, mu = MU,
                  conf.int = TRUE, conf.level = 1 - ALPHA)
I2 <- wilcox.test(Balance ~ Student, data = clients,
                  conf.int = TRUE, conf.level = 1 - ALPHA)

by.ethnicity <- t(sapply(split(clients$Balance, clients$Ethnicity), function(x) {
    INTERVAL(wilcox.test(x, mu = MU, conf.int = TRUE, conf.level = 1 - ALPHA))
}))

intervals <- rbind(centre = INTERVAL(I1), student = INTERVAL(I2), by.ethnicity)

print(intervals)
SAVE_TABLE(intervals, "Results_014")



################################################################
#       5. Линейни модели и избор на най-добрия
################################################################

M1 <- lm(Balance ~ Income, data = clients)
M2 <- lm(Balance ~ Limit,  data = clients)
M3 <- lm(Balance ~ Age,    data = clients)

MODELS <- list(M1 = M1, M2 = M2, M3 = M3)

for (name in names(MODELS)) {
    print(name)
    print(summary(MODELS[[name]]))
}

estimates <- data.frame(
    Variable  = sapply(MODELS, function(m) names(coef(m))[2]),
    Intercept = sapply(MODELS, function(m) coef(m)[[1]]),
    Slope     = sapply(MODELS, function(m) coef(m)[[2]]),
    Std.Error = sapply(MODELS, function(m) summary(m)$coefficients[2, 2]),
    t         = sapply(MODELS, function(m) summary(m)$coefficients[2, 3]),
    p.value   = sapply(MODELS, function(m) summary(m)$coefficients[2, 4]),
    Lower     = sapply(MODELS, function(m) confint(m, level = 1 - ALPHA)[2, 1]),
    Upper     = sapply(MODELS, function(m) confint(m, level = 1 - ALPHA)[2, 2]))

print(estimates)
SAVE_TABLE(estimates, "Results_015")

comparison <- data.frame(
    Variable  = estimates$Variable,
    R2        = sapply(MODELS, function(m) summary(m)$r.squared),
    R2.adj    = sapply(MODELS, function(m) summary(m)$adj.r.squared),
    Sigma     = sapply(MODELS, function(m) summary(m)$sigma),
    MAE       = sapply(MODELS, function(m) mean(abs(residuals(m)))),
    p.value   = estimates$p.value)

SIGNIFICANT         <- comparison$p.value < ALPHA
BEST_NAME           <- names(MODELS)[SIGNIFICANT][which.max(comparison$R2.adj[SIGNIFICANT])]
BEST                <- MODELS[[BEST_NAME]]
comparison$Selected <- names(MODELS) == BEST_NAME

print(comparison)
SAVE_TABLE(comparison, "Results_016")

clients$predicted <- fitted(BEST)
clients$error     <- residuals(BEST)

ERRORS <- function(group) {
    data.frame(Count   = as.vector(table(group)),
               Balance = as.vector(tapply(clients$Balance, group, mean)),
               Bias    = as.vector(tapply(clients$error, group, mean)),
               MAE     = as.vector(tapply(abs(clients$error), group, mean)),
               row.names = levels(group))
}

clients$limit.group <- cut(clients$Limit, right = FALSE,
                           breaks = c(0, 3000, 4500, 6000, Inf),
                           labels = c("under 3000", "3000-4500",
                                      "4500-6000", "over 6000"))

errors.limit     <- ERRORS(clients$limit.group)
errors.ethnicity <- ERRORS(clients$Ethnicity)
errors.student   <- ERRORS(clients$Student)

print(errors.limit); print(errors.ethnicity); print(errors.student)

SAVE_TABLE(errors.limit,     "Results_017")
SAVE_TABLE(errors.ethnicity, "Results_018")
SAVE_TABLE(errors.student,   "Results_019")

SHOWN   = c("Income", "Limit", "Age", "Student", "Balance", "predicted")
largest <- clients[order(-abs(clients$error))[1:8], c(SHOWN, "error")]

print(largest)
SAVE_TABLE(largest, "Results_020")

SAVE_PLOT("Images_007", 3.8, c(1, 2), {
    plot(clients$predicted, clients$Balance, pch = 20, cex = 0.8, col = BLUE,
         xlab = "Модел (долари)", ylab = "Реален дълг (долари)",
         main = "Реален дълг и стойност от модела")
    abline(a = 0, b = 1, col = "red", lwd = 2)

    hist(clients$error, breaks = 30, col = "steelblue", border = "white",
         xlab = "Грешка (долари)", ylab = "Честота",
         main = "Разпределение на грешките")
})

SAVE_VALUES(list(best     = BEST_NAME,
                 rmse     = sqrt(mean(clients$error^2)),
                 mae      = mean(abs(clients$error)),
                 within   = mean(abs(clients$error) <= 200),
                 negative = sum(clients$predicted < 0),
                 zero.at  = -coef(BEST)[[1]] / coef(BEST)[[2]]), "Results_003")

debtors  <- clients[clients$Balance > 0, ]
POSITIVE <- lm(formula(BEST), data = debtors)

SENSITIVITY <- function(model, data) {
    c(Count     = nrow(data),
      Intercept = coef(model)[[1]],
      Slope     = coef(model)[[2]],
      Lower     = confint(model, level = 1 - ALPHA)[2, 1],
      Upper     = confint(model, level = 1 - ALPHA)[2, 2],
      R2        = summary(model)$r.squared,
      Sigma     = summary(model)$sigma)
}

sensitivity <- rbind(all     = SENSITIVITY(BEST, clients),
                     debtors = SENSITIVITY(POSITIVE, debtors))

print(sensitivity)
SAVE_TABLE(sensitivity, "Results_021")

SAVE_VALUES(list(limit.zero  = median(clients$Limit[clients$Balance == 0]),
                 limit.debt  = median(debtors$Limit),
                 below.zero  = sum(clients$predicted < 0 & clients$Balance == 0)),
            "Results_004")

LIMIT_VALUES = c(2000, 4000, 6000, 8000)

new        <- data.frame(Limit = LIMIT_VALUES)
confidence <- predict(BEST, new, interval = "confidence", level = 1 - ALPHA)
prediction <- predict(BEST, new, interval = "prediction", level = 1 - ALPHA)

predictions <- data.frame(Fit        = confidence[, "fit"],
                          Conf.Lower = confidence[, "lwr"],
                          Conf.Upper = confidence[, "upr"],
                          Pred.Lower = prediction[, "lwr"],
                          Pred.Upper = prediction[, "upr"],
                          row.names  = LIMIT_VALUES)

print(predictions)
SAVE_TABLE(predictions, "Results_022")

own <- predict(BEST, clients, interval = "prediction", level = 1 - ALPHA)

SAVE_VALUES(list(coverage = mean(clients$Balance >= own[, "lwr"] &
                                 clients$Balance <= own[, "upr"])), "Results_005")

index  <- sample(nrow(clients), nrow(clients) %/% 2)
first  <- clients[index, ]
second <- clients[-index, ]

HALF         <- lm(formula(BEST), data = first)
first.error  <- residuals(HALF)
second.error <- second$Balance - predict(HALF, second)

R2 <- function(error, real) {
    1 - sum(error^2) / sum((real - mean(real))^2)
}

halves <- data.frame(
    Count     = c(nrow(clients), nrow(first), nrow(second)),
    Intercept = c(coef(BEST)[[1]], coef(HALF)[[1]], NA),
    Slope     = c(coef(BEST)[[2]], coef(HALF)[[2]], NA),
    MAE       = c(mean(abs(clients$error)), mean(abs(first.error)),
                  mean(abs(second.error))),
    RMSE      = c(sqrt(mean(clients$error^2)), sqrt(mean(first.error^2)),
                  sqrt(mean(second.error^2))),
    R2        = c(R2(clients$error, clients$Balance),
                  R2(first.error, first$Balance),
                  R2(second.error, second$Balance)),
    row.names = c("all", "first", "second"))

print(halves)
SAVE_TABLE(halves, "Results_023")



################################################################
#       6. Диагностика на моделите
################################################################

diagnostics <- t(sapply(MODELS, function(m) {
    sw <- shapiro.test(residuals(m))
    bp <- bptest(m)
    dw <- dwtest(m)

    c(SW   = unname(sw$statistic), SW.p = sw$p.value,
      BP   = unname(bp$statistic), BP.p = unname(bp$p.value),
      DW   = unname(dw$statistic), DW.p = dw$p.value)
}))

print(round(diagnostics, 4))
SAVE_TABLE(diagnostics, "Results_024")

K = qnorm(1 - ALPHA / 2)

SAVE_PLOT("Images_008", 9, c(3, 3), {
    for (name in names(MODELS)) {
        m <- MODELS[[name]]

        plot(fitted(m), residuals(m), pch = 20, cex = 0.8, col = BLUE,
             xlab = "Прогноза", ylab = "Остатък",
             main = paste(name, "- остатъци"))
        abline(h = 0, col = "forestgreen", lwd = 2)
        abline(h = K * c(-1, 1) * sd(residuals(m)),
               col = "red", lwd = 2, lty = 4)

        hist(residuals(m), breaks = 30, col = "steelblue", border = "white",
             xlab = "Остатък", ylab = "Честота",
             main = paste(name, "- хистограма"))

        qqnorm(residuals(m), pch = 20, cex = 0.8, col = BLUE,
               xlab = "Теоретични квантили", ylab = "Квантили на остатъците",
               main = paste(name, "- квантили"))
        qqline(residuals(m), col = "red", lwd = 2)
    }
})

STUDENT_COLOR = ifelse(clients$Student == "Yes", "red", BLUE)

SAVE_PLOT("Images_009", 3.8, c(1, 2), {
    plot(clients$Limit, clients$Balance, pch = 20, cex = 0.8, col = BLUE,
         xlab = "Limit", ylab = "Balance",
         main = "Правата по всички и само по длъжниците")
    abline(BEST, col = "red", lwd = 2)
    abline(POSITIVE, col = "forestgreen", lwd = 2, lty = 2)
    abline(h = 0, col = "gray40", lty = 3)

    plot(clients$Limit, clients$Balance, pch = 20, cex = 0.8, col = STUDENT_COLOR,
         xlab = "Limit", ylab = "Balance",
         main = "Студентите спрямо правата на модела")
    abline(BEST, col = "red", lwd = 2)
})



################################################################
#       7. Извод и заключение
################################################################

LEVELS  = c("low", "middle", "high")
BREAKS  = c(-Inf, 200, 800, Inf)
flows   <- table(Real      = cut(clients$Balance, BREAKS,
                                 labels = LEVELS, right = FALSE),
                 Predicted = cut(clients$predicted, BREAKS,
                                 labels = LEVELS, right = FALSE))

print(flows)
SAVE_TABLE(as.data.frame(flows), "Results_025")
