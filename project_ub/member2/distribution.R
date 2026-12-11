# Төслийн хавтсаас ажиллуулах команд: Rscript member2/distribution.R
# Тайлан дотор run_member2(df, "member2") функцийг дуудна. Зөвхөн суурь R ашиглана.

year_month_matrix <- function(x, year, month) {
  years <- sort(unique(year))
  result <- matrix(NA_real_, nrow = length(years), ncol = 12L,
                   dimnames = list(years, 1:12))
  result[cbind(match(year, years), month)] <- x
  result
}

# Ижил жилүүдийг хоёр хувьсагчид сонгоно. Сар бүр анхны түүвэрт
# эзлэх жингээ хадгална. Ингэснээр 2026 оны XI, XII сарыг нөхөхгүй.
resample_years <- function(observed, B, seed) {
  set.seed(seed)
  n_years <- nrow(observed)
  replicate(B, {
    repeat {
      selected <- sample.int(n_years, n_years, replace = TRUE)
      if (all(colSums(observed[selected, , drop = FALSE]) > 0L)) break
    }
    selected
  })
}

interval_estimates <- function(x, profile, selected, variable, unit) {
  month_counts <- colSums(!is.na(profile))
  n <- length(x)
  bootstrap <- apply(selected, 2L, function(index) {
    block <- profile[index, , drop = FALSE]
    center <- sum(month_counts * colMeans(block, na.rm = TRUE)) / n
    month_ss <- colMeans((block - center)^2, na.rm = TRUE)
    c(mean = center, variance = sum(month_counts * month_ss) / (n - 1L))
  })
  limits <- t(apply(bootstrap, 1L, quantile, probs = c(0.025, 0.975),
                    names = FALSE, type = 7L))
  t_limits <- as.numeric(t.test(x)$conf.int)
  chi_limits <- (n - 1L) * var(x) / qchisq(c(0.975, 0.025), df = n - 1L)
  data.frame(variable = variable, parameter = c("mean", "variance"),
             unit = c(unit, if (unit == "°C") "°C²" else "(µg/m³)²"), n = n,
             estimate = c(mean(x), var(x)),
             year_boot_low = limits[, 1L], year_boot_high = limits[, 2L],
             iid_normal_low = c(t_limits[1L], chi_limits[1L]),
             iid_normal_high = c(t_limits[2L], chi_limits[2L]), row.names = NULL)
}

normality_test <- function(x, variable) {
  fit <- shapiro.test(x)
  data.frame(variable = variable, n = length(x), W = unname(fit$statistic),
             p_value = fit$p.value)
}

january_july <- function(profile, variable) {
  difference <- profile[, 1L] - profile[, 7L]
  difference <- difference[is.finite(difference)]
  positive <- sum(difference > 0)
  negative <- sum(difference < 0)
  n <- positive + negative
  p_value <- if (n > 0L) binom.test(positive, n, p = 0.5)$p.value else NA_real_
  data.frame(variable = variable, pairs = length(difference), positive = positive,
             negative = negative, ties = sum(difference == 0),
             median_difference = median(difference), p_value = p_value)
}

plot_shapes <- function(d, path) {
  png(path, width = 1700, height = 1050, res = 165, bg = "white")
  on.exit(dev.off())
  par(mfrow = c(2, 3), mar = c(3.4, 3.9, 2.0, 0.7), mgp = c(2.35, 0.65, 0),
      tcl = -0.22, family = "sans", cex = 0.92, cex.main = 1.08,
      fg = "#445465", col.axis = "#344457", col.lab = "#23384b",
      col.main = "#182b3b", las = 1, bty = "l")
  series <- list(d$temp, d$pm25_ug, log(d$pm25_ug))
  titles <- c("Агаарын температур", "PM2.5", "ln(PM2.5)")
  axis_titles <- c("Температур (°C)", "Агууламж (µg/m³)", "Логарифм утга")
  fills <- c("#86b6e4", "#e89995", "#a9b5ca")
  inks <- c("#236495", "#a73b39", "#475d7c")
  for (i in seq_along(series)) {
    x <- series[[i]]
    h <- hist(x, breaks = "FD", plot = FALSE)
    curve_x <- seq(min(h$breaks), max(h$breaks), length.out = 300L)
    curve_y <- dnorm(curve_x, mean(x), sd(x))
    plot(h, freq = FALSE, col = fills[i], border = "white", main = titles[i],
         xlab = axis_titles[i], ylab = if (i == 1L) "Нягт" else "",
         ylim = c(0, max(h$density, curve_y) * 1.09))
    lines(curve_x, curve_y, col = "#263949", lwd = 2)
  }
  for (i in seq_along(series)) {
    x <- series[[i]]
    qqnorm(x, type = "n", main = "", xlab = "Онолын квантиль",
           ylab = axis_titles[i])
    qqline(x, col = "#536578", lwd = 1.5, lty = 2)
    points(qqnorm(x, plot.it = FALSE), pch = 16, cex = 0.58, col = inks[i])
  }
  invisible(path)
}

plot_months <- function(d, path) {
  png(path, width = 1550, height = 900, res = 155, bg = "white")
  on.exit(dev.off())
  par(mfrow = c(2, 1), mar = c(2.55, 4.35, 1.55, 1.1), mgp = c(2.75, 0.65, 0),
      tcl = -0.22, family = "sans", cex = 0.93, las = 1, bty = "l",
      fg = "#445465", col.lab = "#23384b", col.axis = "#344457")
  years <- sort(unique(d$year))
  offset <- seq(-0.19, 0.19, length.out = length(years))[match(d$year, years)]
  variables <- c("temp", "pm25_ug")
  labels <- c("Агаарын температур (°C)", "PM2.5 (µg/m³)")
  colors <- c("#286b9f", "#ad413e")
  for (i in seq_along(variables)) {
    x <- d[[variables[i]]]
    plot(d$month, x, type = "n", xlim = c(0.6, 12.4), xaxt = "n", ylab = "",
         xlab = "", main = "")
    axis(1, at = 1:12)
    abline(h = axTicks(2), col = "#e4e9ee")
    if (i == 1L) abline(h = 0, col = "#a0aeba", lty = 2)
    points(d$month + offset, x, pch = 21, bg = "#ffffff",
           col = adjustcolor(colors[i], alpha.f = 0.55), cex = 0.86)
    medians <- tapply(x, factor(d$month, levels = 1:12), median)
    lines(1:12, medians, col = colors[i], lwd = 2.25)
    points(1:12, medians, col = colors[i], pch = 16, cex = 0.66)
    mtext(labels[i], side = 3, adj = 0, line = 0.20, font = 2, col = "#182b3b")
    if (i == 2L) mtext("Хуанлийн сар", side = 1, line = 1.65)
  }
  invisible(path)
}

run_member2 <- function(data, out_dir = "member2", B = 10000L, seed = 2402L) {
  required <- c("date", "temp", "pm25_ug", "year", "month", "active_stations")
  stopifnot(all(required %in% names(data)))
  d <- as.data.frame(data)[order(data$date), required, drop = FALSE]
  dates <- as.Date(paste0(d$date, "-01"))
  stopifnot(!anyNA(dates), !anyDuplicated(dates),
            all(format(dates, "%Y-%m") == d$date),
            all(d$year == as.integer(format(dates, "%Y"))),
            all(d$month == as.integer(format(dates, "%m"))),
            all(diff(12L * d$year + d$month) == 1L),
            all(is.finite(d$temp)), all(is.finite(d$pm25_ug)),
            all(d$pm25_ug > 0), all(d$active_stations > 0),
            length(unique(d$year)) > 1L, setequal(d$month, 1:12))
  temp <- year_month_matrix(d$temp, d$year, d$month)
  pm <- year_month_matrix(d$pm25_ug, d$year, d$month)
  selected <- resample_years(!is.na(temp), B, seed)
  estimates <- rbind(interval_estimates(d$temp, temp, selected, "temp", "°C"),
                     interval_estimates(d$pm25_ug, pm, selected, "pm25_ug", "µg/m³"))
  normality <- rbind(normality_test(d$temp, "temp"),
                     normality_test(d$pm25_ug, "pm25_ug"),
                     normality_test(log(d$pm25_ug), "log_pm25_ug"))
  signs <- rbind(january_july(temp, "temp"), january_july(pm, "pm25_ug"))
  signs$p_holm <- p.adjust(signs$p_value, method = "holm")
  fig_dir <- file.path(out_dir, "figures")
  tab_dir <- file.path(out_dir, "tables")
  dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
  dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)
  plot_shapes(d, file.path(fig_dir, "distributions.png"))
  plot_months(d, file.path(fig_dir, "calendar_months.png"))
  write.csv(estimates, file.path(tab_dir, "intervals.csv"), row.names = FALSE,
            fileEncoding = "UTF-8")
  write.csv(normality, file.path(tab_dir, "normality.csv"), row.names = FALSE)
  write.csv(signs, file.path(tab_dir, "january_july.csv"), row.names = FALSE)
  invisible(list(data = d, estimates = estimates, normality = normality,
                 signs = signs, B = B, seed = seed))
}

if (sys.nframe() == 0L) {
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  script_dir <- dirname(normalizePath(sub("^--file=", "", file_arg[1L])))
  csv_path <- file.path(dirname(script_dir), "ub_temp_pm25_clean.csv")
  data <- read.csv(csv_path, fileEncoding = "UTF-8")
  result <- run_member2(data, script_dir)
  print(result$normality, row.names = FALSE)
  print(result$estimates, row.names = FALSE)
  print(result$signs, row.names = FALSE)
}
