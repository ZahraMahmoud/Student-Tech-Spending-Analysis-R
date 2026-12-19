# Student Academic Behaviour, Technology Spending & Early Employment Outcomes
# Data   : Student_Tech_Spending_Numeric.csv & Student_Career_Preferences_Categorical.csv
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. SETUP
# ------------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(readr)    # Fast CSV import [required]
  library(psych)    # Descriptive statistics via describe() [required]
  library(ggplot2)  # Publication-quality charts
  })

set.seed(2026)
dir.create("figures", showWarnings = FALSE)
dir.create("outputs", showWarnings = FALSE)

# Formatting helpers for APA reporting
fmt_p <- function(p) {
  ifelse(p < .001, "< .001", paste0("= ", sub("^0", "", sprintf("%.3f", p))))}
fmt_num <- function(x, d = 2) {
  sub("^(-?)0\\.", "\\1.", sprintf(paste0("%.", d, "f"), x))}
banner <- function(txt) {
  cat("\n", strrep("=", 75), "\n", txt, "\n", strrep("=", 75), "\n", sep = "")}

# Cramer's V effect size for Chi-Square tables
cramers_v <- function(tab) {
  x2 <- suppressWarnings(chisq.test(tab, correct = FALSE))$statistic
  sqrt(as.numeric(x2) / (sum(tab) * min(dim(tab) - 1)))}

interpret_v <- function(v, df_star) {
  th <- c(.10, .30, .50) / sqrt(df_star)
  if (v < th[1]) "negligible" else if (v < th[2]) "small" else if (v < th[3]) "medium" else "large"
}

# Complete Chi-Square workflow (xtabs, prop.table, observed/expected/residuals, Cramer's V, APA)
run_chisq <- function(x, y, xname, yname, label = "") {
  tab <- xtabs(~ x + y, data = data.frame(x = x, y = y))
  names(dimnames(tab)) <- c(xname, yname)
  
  ch <- suppressWarnings(chisq.test(tab))
  mc <- chisq.test(tab, simulate.p.value = TRUE, B = 100000)
  
  n <- sum(tab)
  df <- as.numeric(ch$parameter)
  min_exp <- min(ch$expected)
  pct_lt5 <- mean(ch$expected < 5) * 100
  assumptions_ok <- (min_exp >= 1) && (pct_lt5 <= 20)
  
  v <- cramers_v(tab)
  dfs <- min(dim(tab) - 1)
  p_used <- if (assumptions_ok) ch$p.value else mc$p.value
  
  apa <- sprintf(
    "A chi-square test of independence examined the association between %s and %s. %s, chi-square(%d, N = %d) = %.2f, %sp %s, Cramer's V = %s (%s effect). %s",
    xname, yname,
    if (assumptions_ok) "Expected counts met standard assumptions"
    else sprintf("%d of %d expected counts were below 5 (min = %.2f), so a Monte-Carlo p-value (100,000 simulations) is reported",
                 sum(ch$expected < 5), length(ch$expected), min_exp),
    df, n, ch$statistic,
    if (assumptions_ok) "" else "Monte-Carlo ",
    fmt_p(p_used), fmt_num(v), interpret_v(v, dfs),
    if (p_used < .05) "The association was statistically significant."
    else "The association was not statistically significant."
  )
  
  cat("\n---", label, "---\n")
  cat("Observed frequencies ($observed):\n"); print(ch$observed)
  cat("\nRow proportions (% within", xname, "):\n"); print(round(prop.table(tab, 1), 4))
  cat("\nColumn proportions (% within", yname, "):\n"); print(round(prop.table(tab, 2), 4))
  cat("\nExpected frequencies ($expected):\n"); print(round(ch$expected, 2))
  cat("\nPearson residuals ($residuals):\n"); print(round(ch$residuals, 3))
  cat("\nStandardised (adjusted) residuals ($stdres):\n"); print(round(ch$stdres, 3))
  cat(sprintf("\nChi-square(%d) = %.3f, p = %.4f | Monte-Carlo p = %.4f | Cramer's V = %.3f (%s)\n",
              df, ch$statistic, ch$p.value, mc$p.value, v, interpret_v(v, dfs)))
  cat("\nAPA Interpretation:\n", apa, "\n", sep = "")
  
  list(tab = tab, chisq = ch, mc_p = mc$p.value, p_used = p_used,
       v = v, n = n, df = df, apa = apa)
}

# Dark-mode theme & color palette for ggplot2 figures
pal <- list(bg = "#12161F", grid = "#1E293B", text = "#F8FAFC", axis = "#CBD5E1",
            title = "#38BDF8", sub = "#94A3B8", line = "#E2E8F0", seek = "#64748B")
cols_track <- c("AI & ML" = "#38BDF8", "Cybersecurity" = "#F59E0B",
                "Data Science" = "#2DD4BF", "Software Engineering" = "#A78BFA")
cols_r     <- c("Beginner" = "#64748B", "Intermediate" = "#38BDF8", "Advanced" = "#2DD4BF")
cols_emp   <- c("Seeking Internship" = pal$seek, "Employed Part-Time" = "#38BDF8", "Full-Time Offer" = "#2DD4BF")

theme_proj <- function(base = 13) {
  theme_minimal(base_size = base) +
    theme(
      plot.background   = element_rect(fill = pal$bg, color = NA),
      panel.background  = element_rect(fill = pal$bg, color = NA),
      panel.grid.major  = element_line(color = pal$grid),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = pal$text),
      axis.text         = element_text(color = pal$axis),
      legend.background = element_rect(fill = pal$bg, color = NA),
      strip.text        = element_text(color = pal$text, face = "bold"),
      plot.title        = element_text(face = "bold", size = 15, color = pal$title),
      plot.subtitle     = element_text(color = pal$sub, size = 10.5),
      plot.caption      = element_text(color = pal$sub, size = 8.5),
      plot.title.position = "plot"
    )
}

save_fig <- function(p, file, w = 8.5, h = 5) {
  ggsave(file.path("figures", file), plot = p, width = w, height = h, dpi = 300, bg = pal$bg)
}


# ==============================================================================
# PART I: CORE COURSE REQUIREMENTS (Dr. Noha's Analytical Checklist)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. DATA IMPORT, INSPECTION & MERGING
# ------------------------------------------------------------------------------
banner("1. DATA IMPORT, INSPECTION & MERGING")

numeric_df     <- read_csv("Student_Tech_Spending_Numeric.csv", show_col_types = FALSE)
categorical_df <- read_csv("Student_Career_Preferences_Categorical.csv", show_col_types = FALSE)

print(numeric_df)
print(categorical_df)
names(numeric_df)
names(categorical_df)
if (interactive()) { View(numeric_df); View(categorical_df) }

# Horizontal merge on student_id
merged_df <- merge(numeric_df, categorical_df, by = "student_id")
stopifnot(nrow(merged_df) == 100, !anyDuplicated(merged_df$student_id))
str(merged_df)

num_cols <- c("weekly_study_hours", "monthly_tech_spending_usd", "gpa",
              "online_courses_completed", "monthly_coffee_spending_usd")
cat_cols <- c("preferred_track", "primary_os", "internship_completed",
              "r_proficiency_level", "employment_status")

# Convert categorical variables to ordered factors
merged_df$preferred_track      <- factor(merged_df$preferred_track,
                                         levels = c("AI & ML", "Cybersecurity", "Data Science", "Software Engineering"))
merged_df$primary_os           <- factor(merged_df$primary_os, levels = c("Windows", "macOS", "Linux"))
merged_df$internship_completed <- factor(merged_df$internship_completed, levels = c("No", "Yes"))
merged_df$r_proficiency_level  <- factor(merged_df$r_proficiency_level,
                                         levels = c("Beginner", "Intermediate", "Advanced"))
merged_df$employment_status    <- factor(merged_df$employment_status,
                                         levels = c("Seeking Internship", "Employed Part-Time", "Full-Time Offer"))

# Missing value audit (5 NAs across 5 different students; handled with na.rm = TRUE)
cat("\nMissing values per variable:\n")
print(colSums(is.na(merged_df[, c(num_cols, cat_cols)])))


# ------------------------------------------------------------------------------
# 2. DESCRIPTIVE STATISTICS (na.rm = TRUE enforced throughout)
# ------------------------------------------------------------------------------
banner("2. DESCRIPTIVE STATISTICS")

print(describe(merged_df[, num_cols]))

for (col in num_cols) {
  cat("\n--- Variable:", col, "---\n")
  cat("Mean:   ", round(mean(merged_df[[col]], na.rm = TRUE), 3), "\n")
  cat("Median: ", round(median(merged_df[[col]], na.rm = TRUE), 3), "\n")
  cat("Var:    ", round(var(merged_df[[col]], na.rm = TRUE), 3), "\n")
  cat("SD:     ", round(sd(merged_df[[col]], na.rm = TRUE), 3), "\n")
  cat("IQR:    ", round(IQR(merged_df[[col]], na.rm = TRUE), 3), "\n")
  cat("Range:  ", paste(range(merged_df[[col]], na.rm = TRUE), collapse = " to "), "\n")
  print(summary(merged_df[[col]]))
}

desc_tab <- do.call(rbind, lapply(num_cols, function(v) {
  x <- merged_df[[v]]
  data.frame(
    variable = v, n = sum(!is.na(x)), n_missing = sum(is.na(x)),
    mean = round(mean(x, na.rm = TRUE), 3), median = round(median(x, na.rm = TRUE), 3),
    variance = round(var(x, na.rm = TRUE), 3), sd = round(sd(x, na.rm = TRUE), 3),
    IQR = round(IQR(x, na.rm = TRUE), 3), min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE), skewness = round(psych::skew(x, na.rm = TRUE), 3)
  )
}))


# ------------------------------------------------------------------------------
# 3. REQUIRED BASE-R VISUALISATIONS (hist, boxplot, barplot)
# ------------------------------------------------------------------------------
banner("3. BASE-R PLOTS")

draw_hist <- function() {
  med_tech <- median(merged_df$monthly_tech_spending_usd, na.rm = TRUE)
  hist(merged_df$monthly_tech_spending_usd, breaks = seq(0, 240, by = 20),
       xlim = c(0, 250),
       main = "Distribution of Monthly Tech Spending (USD)",
       xlab = "Monthly Tech Spending ($)", ylab = "Number of Students",
       col = "#2DD4BF", border = "#0F172A")
  abline(v = med_tech, lty = 2, lwd = 2, col = "#F59E0B")
  legend("topright", legend = sprintf("Median ($%.2f)", med_tech), lty = 2, lwd = 2, col = "#F59E0B", bty = "n")
}

draw_box <- function() {
  boxplot(weekly_study_hours ~ preferred_track, data = merged_df,
          main = "Weekly Study Hours by Preferred Career Track",
          xlab = "Preferred Track", ylab = "Weekly Study Hours",
          col = unname(cols_track))
}

draw_bar <- function() {
  track_counts <- table(merged_df$preferred_track)
  bp <- barplot(track_counts, main = "Student Count by Preferred Career Track",
                xlab = "Career Track", ylab = "Number of Students",
                col = "#38BDF8", border = NA, ylim = c(0, max(track_counts) * 1.15))
  text(bp, track_counts, labels = track_counts, pos = 3)
}

draw_hist(); draw_box(); draw_bar()

png("figures/base_01_tech_spending_hist.png", width = 900, height = 520); draw_hist(); invisible(dev.off())
png("figures/base_02_study_hours_boxplot.png", width = 900, height = 520); draw_box(); invisible(dev.off())
png("figures/base_03_track_counts_barplot.png", width = 900, height = 520); draw_bar(); invisible(dev.off())


# ------------------------------------------------------------------------------
# 4. PRIMARY HYPOTHESIS TEST: PREFERRED TRACK x INTERNSHIP COMPLETED
# ------------------------------------------------------------------------------
banner("4. CHI-SQUARE TEST: PREFERRED TRACK x INTERNSHIP COMPLETED")

res_intern <- run_chisq(merged_df$preferred_track, merged_df$internship_completed,
                        "preferred track", "internship completion", label = "Track x Internship")


# ==============================================================================
# PART II: STATISTICAL EXTENSIONS & PUBLICATION FIGURES
# ==============================================================================

# ------------------------------------------------------------------------------
# 5. NORMALITY & CORRELATION ANALYSIS (Does Spending or Study Time Affect GPA?)
# ------------------------------------------------------------------------------
banner("5. NORMALITY & SPEARMAN CORRELATIONS")

norm_tab <- do.call(rbind, lapply(num_cols, function(v) {
  x <- na.omit(merged_df[[v]])
  s <- shapiro.test(x)
  data.frame(variable = v, n = length(x), skewness = round(psych::skew(x), 3),
             shapiro_W = round(unname(s$statistic), 3), shapiro_p = round(s$p.value, 4),
             distribution = ifelse(s$p.value > .05, "Normal", "Right-Skewed"))
}))
print(norm_tab, row.names = FALSE)

# Because tech spending & courses are right-skewed, Spearman rank correlation is used
pairs <- t(combn(num_cols, 2))
cor_tab <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
  a <- pairs[i, 1]; b <- pairs[i, 2]
  ok <- complete.cases(merged_df[[a]], merged_df[[b]])
  ct <- suppressWarnings(cor.test(merged_df[[a]][ok], merged_df[[b]][ok], method = "spearman", exact = FALSE))
  data.frame(var1 = a, var2 = b, n = sum(ok),
             spearman_rho = round(unname(ct$estimate), 3), p_raw = round(ct$p.value, 4))
}))
cor_tab$p_holm <- round(p.adjust(cor_tab$p_raw, "holm"), 4)
print(cor_tab, row.names = FALSE)


# ------------------------------------------------------------------------------
# 6. KEY SIGNIFICANT DISCOVERIES (Employment by Track & Study Hours by R Level)
# ------------------------------------------------------------------------------
banner("6. KEY SIGNIFICANT DISCOVERIES")

# 6a. Preferred Track x Employment Status (Chi-Square + Monte-Carlo)
res_emp <- run_chisq(merged_df$preferred_track, merged_df$employment_status,
                     "preferred track", "employment status", label = "Track x Employment")

# 6b. Weekly Study Hours across R Proficiency Levels (One-way ANOVA + Tukey HSD)
cat("\n--- Weekly Study Hours by R Proficiency Level ---\n")
r_summary <- aggregate(weekly_study_hours ~ r_proficiency_level, data = merged_df,
                       function(x) c(n = length(x), mean = round(mean(x), 2),
                                     sd = round(sd(x), 2), median = round(median(x), 2)))
r_summary <- do.call(data.frame, r_summary)
names(r_summary) <- c("r_proficiency_level", "n", "mean_hours", "sd_hours", "median_hours")
print(r_summary, row.names = FALSE)

aov_r   <- aov(weekly_study_hours ~ r_proficiency_level, data = merged_df)
aov_sum <- summary(aov_r)[[1]]
f_val   <- aov_sum[1, "F value"]
df1_r   <- aov_sum[1, "Df"]
df2_r   <- aov_sum[2, "Df"]
p_r     <- aov_sum[1, "Pr(>F)"]
eta_r   <- aov_sum[1, "Sum Sq"] / sum(aov_sum[, "Sum Sq"])
kw_r    <- kruskal.test(weekly_study_hours ~ r_proficiency_level, data = merged_df)
tukey_r <- TukeyHSD(aov_r)$r_proficiency_level

cat("\nPost-hoc Tukey HSD pairwise comparisons:\n")
print(round(tukey_r, 4))

apa_r <- if (p_r < .05) {
  sprintf(
    "A one-way ANOVA showed a statistically significant difference in weekly study hours across R proficiency levels, F(%d, %d) = %.2f, p %s, eta-squared = %s (confirmed by Kruskal-Wallis H(%d) = %.2f, p %s). Post-hoc Tukey HSD comparisons indicated that Advanced R students studied significantly more (M = %.2f h, SD = %.2f) than both Intermediate (M = %.2f h, p %s) and Beginner (M = %.2f h, p %s) peers, whereas Beginner and Intermediate groups did not differ significantly (p %s).",
    df1_r, df2_r, f_val, fmt_p(p_r), fmt_num(eta_r, 3),
    kw_r$parameter, kw_r$statistic, fmt_p(kw_r$p.value),
    r_summary$mean_hours[3], r_summary$sd_hours[3],
    r_summary$mean_hours[2], fmt_p(tukey_r["Advanced-Intermediate", "p adj"]),
    r_summary$mean_hours[1], fmt_p(tukey_r["Advanced-Beginner", "p adj"]),
    fmt_p(tukey_r["Intermediate-Beginner", "p adj"])
  )
} else {
  sprintf(
    "A one-way ANOVA showed no statistically significant difference in weekly study hours across R proficiency levels, F(%d, %d) = %.2f, p %s, eta-squared = %s.",
    df1_r, df2_r, f_val, fmt_p(p_r), fmt_num(eta_r, 3)
  )
}
cat("\nAPA Interpretation:\n", apa_r, "\n", sep = "")


# ------------------------------------------------------------------------------
# 7. PUBLICATION-QUALITY GGPLOT2 FIGURES (6 Selected Charts)
# ------------------------------------------------------------------------------
banner("7. GENERATING GGPLOT2 FIGURES")

# gg_01: Monthly Tech Spending Distribution
tech <- na.omit(merged_df$monthly_tech_spending_usd)
p1 <- ggplot(data.frame(x = tech), aes(x)) +
  geom_histogram(binwidth = 20, boundary = 0, closed = "left", fill = "#2DD4BF", color = pal$bg, alpha = .9) +
  geom_vline(xintercept = median(tech), color = "#F59E0B", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = mean(tech), color = "#A78BFA", linetype = "dotdash", linewidth = 1) +
  labs(title = sprintf("Monthly Tech Spending Distribution (n = %d)", length(tech)),
       subtitle = sprintf("Skewness = %s (right-skewed) | Amber dashed = median ($%.2f) | Purple dot-dash = mean ($%.2f)",
                          fmt_num(psych::skew(tech)), median(tech), mean(tech)),
       x = "Monthly Tech Spending (USD)", y = "Number of Students",
       caption = "Bins of $20 starting at $0. Mean > median because a few high spenders pull the mean up.") +
  theme_proj()
save_fig(p1, "gg_01_tech_spending_dist.png")

# gg_02: Weekly Study Hours by R Proficiency Level (Significant Finding!)
p2 <- ggplot(subset(merged_df, !is.na(weekly_study_hours)),
             aes(r_proficiency_level, weekly_study_hours, fill = r_proficiency_level)) +
  geom_boxplot(alpha = .85, color = pal$line, outlier.shape = NA, width = .55) +
  geom_jitter(width = .12, alpha = .6, size = 1.8, color = pal$text) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3.5, fill = "#F59E0B", color = pal$bg) +
  scale_fill_manual(values = cols_r) +
  labs(title = "Weekly Study Hours by R Proficiency Level",
       subtitle = sprintf("One-way ANOVA: F(%d, %d) = %.2f, p %s, eta-squared = %s | Advanced learners average %.1f h/week",
                          df1_r, df2_r, f_val, fmt_p(p_r), fmt_num(eta_r, 3), r_summary$mean_hours[3]),
       x = "R Proficiency Level", y = "Weekly Study Hours",
       caption = "Box = IQR with median line; amber diamond = group mean; dots = individual students.") +
  theme_proj() + theme(legend.position = "none")
save_fig(p2, "gg_02_study_hours_by_r_level.png")

# gg_03: Employment Status by Preferred Track (fully computed labels)
emp_pct <- round(100 * prop.table(res_emp$tab, 1), 1)
top_pt  <- names(which.max(emp_pct[, "Employed Part-Time"]))
top_ft  <- names(which.max(emp_pct[, "Full-Time Offer"]))
zero_ft <- rownames(res_emp$tab)[res_emp$tab[, "Full-Time Offer"] == 0]
cap_emp <- if (length(zero_ft) > 0) {
  sprintf("Numbers inside bars are student counts. %s has 0 full-time offers.", paste(zero_ft, collapse = ", "))
} else {
  "Numbers inside bars are student counts."
}

lab3 <- as.data.frame(res_emp$tab); names(lab3) <- c("track", "status", "n")
lab3 <- do.call(rbind, lapply(split(lab3, lab3$track), function(d) { d$pct <- d$n / sum(d$n); d }))
lab3$label <- ifelse(lab3$n > 0, sprintf("%d", lab3$n), "")

p3 <- ggplot(lab3, aes(track, pct, fill = status)) +
  geom_col(width = .65) +
  geom_text(aes(label = label), position = position_stack(vjust = .5), color = pal$text, size = 3.8) +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  scale_fill_manual(values = cols_emp) +
  labs(title = "Employment Status by Preferred Track",
       subtitle = sprintf("Monte-Carlo p %s, Cramer's V = %s | %s leads part-time (%.1f%%); %s leads full-time (%.1f%%)",
                          fmt_p(res_emp$mc_p), fmt_num(res_emp$v),
                          top_pt, emp_pct[top_pt, "Employed Part-Time"],
                          top_ft, emp_pct[top_ft, "Full-Time Offer"]),
       x = "Preferred Career Track", y = "Share of Students", fill = "Employment Status",
       caption = cap_emp) +
  theme_proj()
save_fig(p3, "gg_03_employment_by_track.png", 9.5, 5.4)

# gg_05: Standardised Residuals Heatmap
mk_res <- function(r, nm) {
  d <- as.data.frame(as.table(r$chisq$stdres)); names(d) <- c("track", "outcome", "z"); d$test <- nm; d
}
rs <- rbind(mk_res(res_intern, "Internship completed"), mk_res(res_emp, "Employment status"))
rs$track <- factor(rs$track, levels = rev(levels(merged_df$preferred_track)))
rs$test  <- factor(rs$test, levels = c("Internship completed", "Employment status"))

p5 <- ggplot(rs, aes(outcome, track, fill = z)) +
  geom_tile(color = pal$bg, linewidth = 1) +
  geom_text(aes(label = sprintf("%.2f", z)), color = "white", size = 3.8) +
  facet_wrap(~test, scales = "free_x") +
  scale_fill_gradient2(low = "#F43F5E", mid = "#1E293B", high = "#2DD4BF",
                       midpoint = 0, limits = c(-3.5, 3.5), name = "Adj. residual") +
  labs(title = "Where Do the Associations Come From? Adjusted Residuals",
       subtitle = "Values beyond +/-1.96 mark cells with significantly more (teal) or fewer (red) students than expected",
       x = NULL, y = NULL) +
  theme_proj(12) + theme(panel.grid = element_blank(), axis.text.x = element_text(angle = 20, hjust = 1))
save_fig(p5, "gg_05_residual_heatmaps.png", 11, 5)

# gg_06: Internship Completion by Preferred Track
l6 <- as.data.frame(res_intern$tab); names(l6) <- c("track", "internship", "n")
l6 <- do.call(rbind, lapply(split(l6, l6$track), function(d) { d$pct <- d$n / sum(d$n); d }))

p6 <- ggplot(l6, aes(track, pct, fill = internship)) +
  geom_col(width = .65) +
  geom_text(aes(label = sprintf("%d (%.0f%%)", n, 100 * pct)),
            position = position_stack(vjust = .5), color = pal$text, size = 3.6) +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  scale_fill_manual(values = c(No = pal$seek, Yes = "#2DD4BF")) +
  labs(title = "Internship Completion by Preferred Track",
       subtitle = sprintf("chi-square(%d, N = %d) = %.2f, p %s, Cramer's V = %s: no significant association",
                          res_intern$df, res_intern$n, res_intern$chisq$statistic,
                          fmt_p(res_intern$p_used), fmt_num(res_intern$v)),
       x = "Preferred Career Track", y = "Share of Students", fill = "Internship completed") +
  theme_proj()
save_fig(p6, "gg_06_internship_by_track.png")

# gg_09: Normal Q-Q Plots
nice_names <- c(
  weekly_study_hours = "Study hours",
  monthly_tech_spending_usd = "Tech spending",
  gpa = "GPA",
  online_courses_completed = "Online courses",
  monthly_coffee_spending_usd = "Coffee spending"
)
qq_df <- do.call(rbind, lapply(num_cols, function(v) {
  x <- sort(na.omit(merged_df[[v]]))
  data.frame(var = unname(nice_names[v]), theo = qnorm(ppoints(length(x))), samp = x)
}))

p9 <- ggplot(qq_df, aes(theo, samp)) +
  geom_point(color = "#38BDF8", alpha = .8, size = 1.6) +
  geom_qq_line(aes(sample = samp), color = "#F59E0B", inherit.aes = FALSE) +
  facet_wrap(~var, scales = "free_y") +
  labs(title = "Normal Q-Q Plots: Assessing Variable Distributions",
       subtitle = "Points hugging the line = approximately normal; curved upper tail = right skew (tech spending, courses)",
       x = "Theoretical normal quantiles", y = "Sample values") +
  theme_proj(11)
save_fig(p9, "gg_09_qq_plots.png", 10, 6)


# ------------------------------------------------------------------------------
# 8. EXPORT CLEAN TABLES & LOCAL SESSION INFO
# ------------------------------------------------------------------------------
banner("8. EXPORTING OUTPUTS")

chi_summary <- data.frame(
  test = c("Track x Internship", "Track x Employment"),
  n = c(res_intern$n, res_emp$n),
  chi2 = round(c(res_intern$chisq$statistic, res_emp$chisq$statistic), 3),
  df = c(res_intern$df, res_emp$df),
  p_pearson = round(c(res_intern$chisq$p.value, res_emp$chisq$p.value), 4),
  p_montecarlo = round(c(res_intern$mc_p, res_emp$mc_p), 4),
  cramers_v = round(c(res_intern$v, res_emp$v), 3)
)

tukey_df <- data.frame(comparison = rownames(tukey_r), round(tukey_r, 4), row.names = NULL)

write.csv(merged_df, "outputs/merged_clean_dataset.csv", row.names = FALSE)
write.csv(desc_tab, "outputs/table_descriptives.csv", row.names = FALSE)
write.csv(norm_tab, "outputs/table_normality.csv", row.names = FALSE)
write.csv(cor_tab, "outputs/table_correlations.csv", row.names = FALSE)
write.csv(chi_summary, "outputs/table_chisquare_summary.csv", row.names = FALSE)
write.csv(r_summary, "outputs/table_study_hours_by_r.csv", row.names = FALSE)
write.csv(tukey_df, "outputs/table_tukey_r.csv", row.names = FALSE)
writeLines(c(res_intern$apa, "", res_emp$apa, "", apa_r), "outputs/apa_interpretations.txt")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")

cat("Saved", length(list.files("figures", pattern = "png$")), "figures and 9 output files.\n")
banner("DONE")