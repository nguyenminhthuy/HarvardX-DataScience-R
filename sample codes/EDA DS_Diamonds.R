# diamonds_analysis_dynamic.R
# EDA → Quantitative analysis → Regression → Prediction
# - Data object: df (default uses ggplot2::diamonds)
# - Insights printed via cat() dynamically
# - Plots printed to RStudio Plots pane
#
# Required packages: ggplot2, dplyr, ggridges, car, scales
# If missing, the script attempts to install them.

# =========================
# 0. SETUP
# =========================
required_pkgs <- c("ggplot2", "dplyr", "ggridges", "car", "scales")
new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[, "Package"])]

if (length(new_pkgs) > 0) {
  install.packages(new_pkgs, dependencies = TRUE)
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(ggridges)
  library(car)
  library(scales)
})

# =========================
# 1. LOAD DATA (use df variable)
# =========================
# Default: use ggplot2::diamonds
df <- ggplot2::diamonds

# If you want to use your own data, assign it to df before sourcing:
# df <- read.csv("mydata.csv") OR df <- my_dataframe

cat("\n=== START: Diamonds analysis (dynamic insights) ===\n")
cat("Rows:", nrow(df), "Cols:", ncol(df), "\n\n")

# Global ggplot theme (slightly polished)
theme_set(
  theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      axis.title = element_text(face = "bold"),
      legend.position = "none"
    )
)

# Helper: pretty number
fmt <- function(x) {
  if (is.numeric(x)) prettyNum(round(x, 2), big.mark = ",") else as.character(x)
}

# ---------- KIỂM TRA GIÁ TRỊ THIẾU (NA) ----------
cat("\n--- KIỂM TRA DỮ LIỆU THIẾU (NA) ---\n")

na_summary <- colSums(is.na(df))
if (any(na_summary > 0)) {
  cat("Các biến có giá trị thiếu:\n")
  print(na_summary[na_summary > 0])
  
  cat("\n--- TIẾN HÀNH XỬ LÝ ---\n")
  # Thay NA trong biến số = mean, biến phân loại = "Unknown"
  df <- df %>%
    mutate(across(where(is.numeric), 
                  ~ ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
    mutate(across(where(is.character), 
                  ~ ifelse(is.na(.), "Unknown", .)))
  
  cat("✅ Đã thay NA trong biến số bằng mean và trong biến phân loại bằng 'Unknown'.\n")
  
} else {
  cat("✅ Không có giá trị thiếu trong dataset.\n")
}

cat("\n--- KIỂM TRA LẠI SAU XỬ LÝ ---\n")
print(colSums(is.na(df)))
cat("\n✅ Dữ liệu đã sẵn sàng cho bước mô tả thống kê.\n")

# =========================
# 2. FUNCTIONS: DYNAMIC INSIGHTS
# =========================

# ---------- Categorical summary + insight ----------
summarize_categorical <- function(data, var_name) {
  tbl <- data %>%
    group_by(level = .data[[var_name]]) %>%
    summarise(Count = n(), .groups = "drop") %>%
    arrange(desc(Count)) %>%
    mutate(Percentage = 100 * Count / sum(Count))
  return(tbl)
}

insight_categorical <- function(tbl, var_name) {
  top_level <- as.character(tbl$level[1])
  top_pct <- tbl$Percentage[1]
  n_levels <- nrow(tbl)
  small_levels <- tbl %>% filter(Percentage < 5) %>% pull(level)
  cat("\n--- INSIGHT (categorical):", var_name, "---\n")
  cat(sprintf("• Số nhóm: %d. Nhóm phổ biến nhất: %s (%.1f%%).\n", n_levels, top_level, top_pct))
  if (top_pct > 50) {
    cat("  → Nhóm này vượt trội (chiếm đa số >50%).\n")
  } else if (top_pct > 30) {
    cat("  → Nhóm này chiếm ưu thế (30–50%).\n")
  } else {
    cat("  → Phân bố khá cân bằng giữa các nhóm.\n")
  }
  if (length(small_levels) > 0) {
    cat("  → Một số nhóm rất ít (<5%):", paste(small_levels, collapse = ", "), ".\n")
  }
  cat("  → Gợi ý: nếu mục tiêu phân tích nhóm, cân nhắc gộp nhóm rất nhỏ để tránh nhiễu.\n")
}

# ---------- Numeric summary + insight ----------
summarize_numeric <- function(data, var_name) {
  vec <- data[[var_name]]
  s <- list(
    Variable = var_name,
    N = sum(!is.na(vec)),
    Mean = mean(vec, na.rm = TRUE),
    Median = median(vec, na.rm = TRUE),
    SD = sd(vec, na.rm = TRUE),
    Min = min(vec, na.rm = TRUE),
    Q1 = quantile(vec, 0.25, na.rm = TRUE),
    Q3 = quantile(vec, 0.75, na.rm = TRUE),
    Max = max(vec, na.rm = TRUE),
    IQR = IQR(vec, na.rm = TRUE),
    Skewness = ifelse(sd(vec, na.rm = TRUE) > 0,
                      sum(((vec - mean(vec, na.rm=TRUE))/sd(vec, na.rm=TRUE))^3, 
                          na.rm=TRUE) / length(na.omit(vec)), NA)
  )
  return(s)
}

insight_numeric <- function(s) {
  cat("\n--- INSIGHT (numeric):", s$Variable, "---\n")
  cat(sprintf("• N = %d. Mean = %s; Median = %s; SD = %s.\n", s$N, 
              fmt(s$Mean), fmt(s$Median), fmt(s$SD)))
  
  cat(sprintf("• Range: [%s — %s]. Q1 = %s, Q3 = %s, IQR = %s.\n", 
              fmt(s$Min), fmt(s$Max), fmt(s$Q1), fmt(s$Q3), fmt(s$IQR)))
  
  if (!is.na(s$Skewness)) {
    if (s$Skewness > 1) {
      cat("  → Phân bố lệch phải rõ (skewness >", 1, "). Có nhiều giá trị lớn/ngoại lệ.\n")
    } else if (s$Skewness > 0.5) {
      cat("  → Phân bố hơi lệch phải (skewness 0.5–1).\n")
    } else if (s$Skewness < -1) {
      cat("  → Phân bố lệch trái rõ.\n")
    } else if (s$Skewness < -0.5) {
      cat("  → Phân bố hơi lệch trái.\n")
    } else {
      cat("  → Phân bố gần đối xứng.\n")
    }
  }
  
  if (!is.na(s$SD) && s$Mean != 0) {
    if (s$SD > 0.5 * abs(s$Mean)) {
      cat("  → SD > 50% mean → dữ liệu phân tán mạnh, có thể có outliers.\n")
    } else {
      cat("  → Dữ liệu có độ biến thiên vừa phải.\n")
    }
  }
  cat("  → Gợi ý: nếu skewness mạnh, cân nhắc log-transform trước khi modeling.\n")
}

# =========================
# 3. RUN CATEGORICAL ANALYSIS (dynamic)
# =========================
# Choose categorical vars (prefer factors/characters)
categorical_vars <- names(df)[sapply(df, function(x) is.factor(x) || is.character(x))]

if (length(categorical_vars) == 0) {
  # fallback: small number of unique values
  categorical_vars <- names(df)[sapply(df, function(x) length(unique(x)) < 15)]
}

cat("\n--- CATEGORICAL VARIABLES DETECTED ---\n")
print(categorical_vars)

for (v in categorical_vars) {
  if (!v %in% names(df)) next
  tbl <- summarize_categorical(df, v)
  print(tbl)
  insight_categorical(tbl, v)
  # Plot: bar chart with percent labels
  p <- tbl %>%
    mutate(lab = paste0(round(Percentage, 1), "%")) %>%
    ggplot(aes(x = reorder(level, -Count), y = Count, fill = level)) +
    geom_col() +
    geom_text(aes(label = lab), vjust = -0.5, size = 3) +
    labs(title = paste("Count by", v), x = v, y = "Count") +
    scale_y_continuous(labels = scales::comma)
  print(p)
}

# =========================
# 4. RUN NUMERIC ANALYSIS (dynamic)
# =========================
# Choose numeric vars
numeric_vars <- names(df)[sapply(df, is.numeric)]
cat("\n--- NUMERIC VARIABLES DETECTED ---\n")
print(numeric_vars)

num_summaries <- list()
for (v in numeric_vars) {
  s <- summarize_numeric(df, v)
  num_summaries[[v]] <- s
  insight_numeric(s)
}

# Histograms with density overlay (nice for non-specialists)
plot_histogram_nice <- function(data, var_name, bins = 40) {
  if (!var_name %in% names(data)) return(invisible(NULL))
  vec <- data[[var_name]]
  
  # scale density to match count visually
  dens <- density(vec, na.rm = TRUE)
  
  p <- ggplot(data, aes(x = .data[[var_name]])) +
    geom_histogram(aes(y = ..count..), bins = bins, fill = "#66c2a5", color = "white") +
    geom_line(data = data.frame(x = dens$x, y = dens$y * (max(hist(vec, plot = FALSE)$counts) / max(dens$y))),
              aes(x = x, y = y), color = "#3288bd", size = 0.8) +
    geom_vline(xintercept = mean(vec, na.rm = TRUE), color = "#d73027", linetype = "dashed") +
    labs(title = paste("Distribution of", var_name),
         subtitle = paste("Mean (dashed red):", fmt(mean(vec, na.rm = TRUE))),
         x = var_name, y = "Count")
  
  print(p)
}

for (v in numeric_vars) {
  plot_histogram_nice(df, v)
}

# =========================
# 5. RELATIONSHIPS: numeric vs numeric & numeric vs categorical
# =========================

# 5.1 Correlation with price
if ("price" %in% numeric_vars) {
  cont_vars <- setdiff(numeric_vars, "price")
  cor_vals <- sapply(cont_vars, function(v) {
    cor(df[[v]], df$price, use = "complete.obs")
  })
  cor_df <- data.frame(Variable = cont_vars, Cor = round(cor_vals, 3))
  cat("\n--- CORRELATION WITH price ---\n")
  print(cor_df)
  cat("\n--- INSIGHT (correlation) ---\n")
  
  for (i in seq_len(nrow(cor_df))) {
    vname <- as.character(cor_df$Variable[i]); r <- cor_df$Cor[i]
    strength <- ifelse(abs(r) > 0.8, "rất mạnh",
                       ifelse(abs(r) > 0.6, "mạnh",
                              ifelse(abs(r) > 0.4, "vừa", "yếu")))
    cat(sprintf("• %s vs price: r = %0.3f (%s)\n", vname, r, strength))
  }
  cat("→ Gợi ý: chọn biến có tương quan cao (nhưng kiểm tra đa cộng tuyến nếu chọn nhiều biến kích thước).\n\n")
}

# 5.2 Scatter plots (price vs numeric)
plot_scatter_trend <- function(data, xvar, yvar = "price", sample_n = 10000) {
  if (!(xvar %in% names(data) && yvar %in% names(data))) return(invisible(NULL))
  ds <- data
  
  if (nrow(ds) > sample_n) {
    set.seed(1); ds <- ds %>% sample_n(sample_n)
  }
  
  p <- ggplot(ds, aes_string(x = xvar, y = yvar)) +
    geom_point(alpha = 0.25, color = "#2b8cbe", size = 1) +
    geom_smooth(method = "lm", se = FALSE, color = "#d73027") +
    labs(title = paste(yvar, "vs", xvar), x = xvar, y = yvar)
  
  print(p)
}

if ("price" %in% names(df)) {
  for (x in setdiff(numeric_vars, "price")) {
    plot_scatter_trend(df, x, "price")
  }
}

# 5.3 price by categorical: mean ± SE (dot + error bar)
plot_price_by_cat <- function(data, catvar) {
  if (!catvar %in% names(data) || !"price" %in% names(data)) return(NULL)
  
  tbl <- data %>%
    group_by(level = .data[[catvar]]) %>%
    summarise(mean_price = mean(price, na.rm = TRUE),
              sd_price = sd(price, na.rm = TRUE),
              n = n(),
              se = sd_price / sqrt(n),
              .groups = "drop") %>%
    arrange(desc(mean_price))
  
  p <- ggplot(tbl, aes(x = reorder(level, -mean_price), y = mean_price)) +
    geom_point(size = 3, color = "#fc8d62") +
    geom_errorbar(aes(ymin = mean_price - se, ymax = mean_price + se), width = 0.2) +
    labs(title = paste("Mean price ± SE by", catvar), x = catvar, y = "Mean price") +
    scale_y_continuous(labels = dollar_format(prefix = "$"))
  
  print(p)
  
  return(tbl)
}

for (catv in categorical_vars) {
  tbl <- plot_price_by_cat(df, catv)
  
  if (!is.null(tbl)) {
    cat(sprintf("\n--- INSIGHT (price by %s) ---\n", catv))
    top <- tbl$level[1]; bottom <- tbl$level[nrow(tbl)]
    cat(sprintf("• Highest mean price: %s (mean = %s)\n", top, fmt(tbl$mean_price[1])))
    cat(sprintf("• Lowest mean price: %s (mean = %s)\n", bottom, fmt(tbl$mean_price[nrow(tbl)])))
    overall_sd <- sd(df$price, na.rm = TRUE)
    diff_pct <- (tbl$mean_price[1] - tbl$mean_price[nrow(tbl)]) / mean(df$price, na.rm = TRUE)
    if (diff_pct < 0.1) {
      cat("  → Difference between highest & lowest groups <10% of overall mean: effect size is small (adjustment level).\n")
    } else {
      cat("  → Noticeable difference between groups.\n")
    }
  }
}

# =========================
# 6. QUANTITATIVE TESTS: ANOVA (categorical) & Correlation matrix (numeric)
# =========================

run_anova <- function(data, catvar) {
  if (!catvar %in% names(data) || !"price" %in% names(data)) return(NULL)
  
  form <- as.formula(paste("price ~", catvar))
  a <- aov(form, data = data)
  s <- summary(a)
  pval <- s[[1]][["Pr(>F)"]][1]
  cat(sprintf("\nANOVA: price ~ %s: p-value = %s\n", catvar, format(pval, scientific = TRUE)))
  
  if (!is.na(pval) && pval < 0.05) {
    cat("→ Có khác biệt trung bình price giữa nhóm (p < 0.05).\n")
  } else {
    cat("→ Không phát hiện khác biệt đáng kể.\n")
  }
  return(list(aov = a, pval = pval))
}

for (catv in categorical_vars) {
  run_anova(df, catv)
}

# Correlation matrix (numeric vars)
num_for_corr <- intersect(numeric_vars, names(df))
if (length(num_for_corr) >= 2) {
  cor_mat <- cor(df[, num_for_corr], use = "complete.obs")
  cat("\n--- Correlation matrix (numeric vars) ---\n")
  print(round(cor_mat, 3))
}

# =========================
# 7. MULTICOLLINEARITY CHECK (VIF)
# =========================
cont_for_vif <- intersect(c("carat","x","y","z"), names(df))
if (length(cont_for_vif) >= 2 && "price" %in% names(df)) {
  form_vif <- as.formula(paste("price ~", paste(cont_for_vif, collapse = " + ")))
  model_vif <- lm(form_vif, data = df)
  
  vifs <- vif(model_vif)
  cat("\n--- VIF values ---\n")
  print(round(vifs, 3))
  
  cat("→ If VIF > 5 (or >10) consider multicollinearity issues.\n")
  high_vif_vars <- names(vifs[vifs > 5])
  
  if (length(high_vif_vars) > 0) {
    cat("  → High VIF variables suggested for review:", paste(high_vif_vars, collapse = ", "), "\n")
  }
}

# =========================
# 8. REGRESSION MODELS (basic, full, reduced) + diagnostics
# =========================
cat("\n--- Regression modeling ---\n")
cont_predictors <- cont_for_vif

# Basic model (continuous predictors)
if ("price" %in% names(df) && length(cont_predictors) >= 1) {
  form_basic <- as.formula(paste("price ~", paste(cont_predictors, collapse = " + ")))
  model_basic <- lm(form_basic, data = df)
  cat("\nModel basic (continuous predictors):\n")
  print(summary(model_basic))
  cat(sprintf("R2: %0.4f; Adj R2: %0.4f\n", 
              summary(model_basic)$r.squared, summary(model_basic)$adj.r.squared))
}

# Full model (continuous + categorical)
cats_present <- categorical_vars[categorical_vars %in% names(df)]
if (length(cats_present) > 0 && exists("model_basic")) {
  all_predictors <- c(cont_predictors, cats_present)
  form_full <- as.formula(paste("price ~", paste(all_predictors, collapse = " + ")))
  model_full <- lm(form_full, data = df)
  cat("\nModel full (continuous + categorical):\n")
  print(summary(model_full))
  cat(sprintf("R2: %0.4f; Adj R2: %0.4f\n", summary(model_full)$r.squared, summary(model_full)$adj.r.squared))
}

# Reduced model: carat + categorical (practical choice)
if ("carat" %in% names(df) && length(cats_present) > 0) {
  form_reduced <- as.formula(paste("price ~ carat +", paste(cats_present, collapse = " + ")))
  model_reduced <- lm(form_reduced, data = df)
  cat("\nModel reduced (carat + categorical):\n")
  print(summary(model_reduced))
  cat(sprintf("R2: %0.4f; Adj R2: %0.4f\n", summary(model_reduced)$r.squared, summary(model_reduced)$adj.r.squared))
  cat("\nVIF (reduced model):\n"); print(round(vif(model_reduced), 3))
}

cat("\n--- Regression insights ---\n")
if (exists("model_reduced")) {
  cat("• model_reduced is a balanced, interpretable choice (carat + categorical).\n")
}

if (exists("model_full")) {
  cat("• model_full may give higher R2 but consider multicollinearity/overfitting.\n")
}

# Diagnostic plots for reduced model (if exists)
if (exists("model_reduced")) {
  p_res1 <- ggplot(model_reduced, aes(.fitted, .resid)) +
    geom_point(alpha = 0.3) + geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
    labs(title = "Residuals vs Fitted (reduced model)", x = "Fitted", y = "Residuals")
  
  p_res2 <- ggplot(model_reduced, aes(.resid)) +
    geom_histogram(bins = 40, fill = "#8da0cb", color = "white") +
    labs(title = "Residuals distribution (reduced model)", x = "Residuals", y = "Count")
  
  p_res3 <- ggplot(model_reduced, aes(sample = .resid)) + stat_qq(alpha = 0.3) + stat_qq_line(color = "red") +
    labs(title = "QQ-plot of residuals (reduced model)")
  
  print(p_res1); print(p_res2); print(p_res3)
  
  cat("→ Check these plots to assess linear model assumptions (linearity, homoscedasticity, normality of residuals).\n")
}

# =========================
# 9. PREDICTION EXAMPLES (dynamic)
# =========================
if (exists("model_reduced")) {
  cat("\n--- Prediction examples (reduced model) ---\n")
  levels_cut <- if ("cut" %in% names(df)) levels(as.factor(df$cut)) else NULL
  levels_color <- if ("color" %in% names(df)) levels(as.factor(df$color)) else NULL
  levels_clarity <- if ("clarity" %in% names(df)) levels(as.factor(df$clarity)) else NULL
  
  new_examples <- data.frame(
    carat = c(0.5, 1.0, 2.0),
    
    cut = factor(c(
      if (!is.null(levels_cut) && "Ideal" %in% levels_cut) "Ideal" else levels_cut[1],
      if (!is.null(levels_cut) && "Premium" %in% levels_cut) "Premium" else levels_cut[1],
      if (!is.null(levels_cut) && "Very Good" %in% levels_cut) "Very Good" else levels_cut[1]
    ), levels = levels_cut),
    
    color = factor(c(
      if (!is.null(levels_color) && "G" %in% levels_color) "G" else levels_color[1],
      if (!is.null(levels_color) && "E" %in% levels_color) "E" else levels_color[1],
      if (!is.null(levels_color) && "H" %in% levels_color) "H" else levels_color[1]
    ), levels = levels_color),
    
    clarity = factor(c(
      if (!is.null(levels_clarity) && "SI1" %in% levels_clarity) "SI1" else levels_clarity[1],
      if (!is.null(levels_clarity) && "VS2" %in% levels_clarity) "VS2" else levels_clarity[1],
      if (!is.null(levels_clarity) && "VVS2" %in% levels_clarity) "VVS2" else levels_clarity[1]
    ), levels = levels_clarity)
  )
  
  print(new_examples)
  preds <- predict(model_reduced, newdata = new_examples, interval = "prediction", level = 0.95)
  preds_df <- cbind(new_examples, as.data.frame(round(preds, 0)))
  print(preds_df)
  cat("\nINSIGHT (prediction): Above are predicted prices with 95% prediction intervals.\n")
}

# =========================
# 10. FINAL SUMMARY (dynamic)
# =========================
cat("\n=== FINAL SUMMARY ===\n")
if (exists("cor_df")) {
  best <- cor_df %>% arrange(desc(abs(Cor))) %>% slice(1)
  cat(sprintf("• Top correlated numeric with price: %s (r = %0.3f)\n", 
              best$Variable, best$Cor))
}
cat("• General suggestion: carat is the most influential predictor; cut/color/clarity are adjustments.\n")
cat("• For interpretable models, use reduced model (carat + categorical). For max accuracy consider regularization on full model.\n")
cat("=== END ===\n")
