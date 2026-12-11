# Сарын өгөгдлийг төслийн тайлан болон гишүүн 3-ын шинжилгээнд ижил байдлаар уншина.
read_months <- function(path = "ub_temp_pm25_clean.csv") {
  d <- read.csv(path, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  columns <- c("date", "temp", "active_stations", "pm25_mg", "pm25_ug",
               "year", "month", "season_group")
  if (!all(columns %in% names(d)) || !nrow(d) || anyNA(d[columns])) {
    stop("CSV-ийн шаардлагатай багана эсвэл сарын утга дутуу байна.")
  }

  d <- d[order(d$date), , drop = FALSE]
  dates <- as.Date(paste0(d$date, "-01"), format = "%Y-%m-%d")
  if (anyNA(dates) || anyDuplicated(d$date) ||
      !all(format(dates, "%Y-%m") == d$date) ||
      !all(d$date == sprintf("%04d-%02d", d$year, d$month)) ||
      !all(diff(12L * d$year + d$month) == 1L)) {
    stop("Огноо, жил, сарын баганууд болон сарын дарааллыг шалгана уу.")
  }

  groups <- c("Хүйтэн (< 0°C)", "Дулаан (>= 0°C)")
  expected <- ifelse(d$temp < 0, groups[1L], groups[2L])
  if (!all(is.finite(d$temp)) || !all(d$season_group == expected)) {
    stop("Температур ба 0 °C-ийн заагаар тогтоосон бүлэг зөрж байна.")
  }
  if (!all(is.finite(d$pm25_ug)) || !all(is.finite(d$pm25_mg)) ||
      !isTRUE(all.equal(d$pm25_ug, 1000 * d$pm25_mg, tolerance = 1e-10)) ||
      !all(is.finite(d$active_stations) & d$active_stations > 0)) {
    stop("PM2.5-ын хэмжих нэгж болон ажилласан станцын тоог шалгана уу.")
  }
  d$season_group <- factor(d$season_group, levels = groups)
  rownames(d) <- NULL
  d
}

# Командын мөрөөс ажиллуулахад өгөгдлийг уншаад үндсэн шалгалтын дүнг хэвлэнэ.
if (sys.nframe() == 0L) {
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  root <- dirname(normalizePath(sub("^--file=", "", arg[1L])))
  data <- read_months(file.path(root, "ub_temp_pm25_clean.csv"))
  cat(sprintf("%s – %s | %d сар\n", min(data$date), max(data$date), nrow(data)))
  print(table(data$season_group))
}
