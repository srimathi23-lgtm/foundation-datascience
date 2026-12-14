# 11/12/2026
# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 11 - Reading Data into R, Nested Lists and an S3 Class for
#                 Data Quality
# Data: readr example files (fwf-sample.txt, epa78.txt, challenge.csv,
#       example.log); sw_people and sw_planets (repurrrsive)
# ============================================================================
suppressPackageStartupMessages({ library(readr); library(repurrrsive) })
cat("EXPERIMENT 11 - Reading Data into R, Nested Lists and an S3 Class\n")
cat("=================================================================\n\n")
dir.create("output", showWarnings = FALSE)

# ---- Step 1: read files of different layouts ----
cat("[1] Example files shipped with readr:", paste(readr_example(), collapse = ", "), "\n")

# (a) fixed-width text: name 20 chars, state 10 chars, code 12 chars
fwf<- read.fwf(readr_example("fwf-sample.txt"), widths = c(20, 10, 12),
               col.names = c("name", "state", "code"), strip.white = TRUE)
cat("\n(a) fwf-sample.txt with read.fwf(widths = c(20, 10, 12)):\n"); print(fwf)

# (b) epa78.txt: 1978 EPA car guide, fixed columns found by inspecting the file
epa_lines <- readLines(readr_example("epa78.txt"))
cat("\n(b) epa78.txt: every line is", unique(nchar(epa_lines)), "characters; first two lines:\n")
writeLines(epa_lines[1:2])
epa<- read.fwf(readr_example("epa78.txt"),
               widths = c(37, 2, 4, 3, 6, 3, 5, 3, 5, 3, -8, 21, 8),
               col.names = c("model", "class", paste0(c("pass", "lugg"), rep(1:4, each = 2)),
                             "model_again", "record_id"),
               strip.white = TRUE, colClasses = c("character", "integer", rep("integer", 8),
                                                  "character", "character"))
# record_id = year (2 digits) + maker code (3) + line number (3); line < 50 marks the maker's header line
epa$maker_code <- substr(epa$record_id, 3, 5)
is_maker <- as.integer(substr(epa$record_id, 6, 8)) < 50
makers<- setNames(epa$model[is_maker], epa$maker_code[is_maker])
epa$maker <- makers[epa$maker_code]
cars<- epa[!is_maker & !is.na(epa$class), ]
cars$max_volume <- apply(cars[, paste0("pass", 1:4)] + cars[, paste0("lugg", 1:4)], 1,
                         function(v) if (all(is.na(v))) NA else max(v, na.rm = TRUE))
cat("Model name repeated correctly on every line:", all(epa$model == epa$model_again), "\n")
cat("Car lines:", nrow(cars), "| maker header lines:", sum(is_maker), "\n")
print(cars[, c("maker", "model", "class", "pass1", "lugg1", "pass2", "lugg2", "max_volume")],
      row.names = FALSE)
size_names <- c("two-seater", "minicompact", "subcompact", "compact", "mid-size", "large",
                "small wagon", "mid-size wagon", "large wagon")
vc<- cars[!is.na(cars$max_volume), ]
vol_by_class <- data.frame(class = sort(unique(vc$class)),
                           size_class = size_names[sort(unique(vc$class))],
                           models = as.vector(table(vc$class)),
                           min_volume = as.vector(tapply(vc$max_volume, vc$class, min)),
                           max_volume = as.vector(tapply(vc$max_volume, vc$class, max)))
cat("EPA size class code vs largest interior volume (passenger + luggage, cubic feet):\n")
print(vol_by_class, row.names = FALSE)

# (c) challenge.csv: the type changes after row 1000
f_ch <- readr_example("challenge.csv")
first1000 <- read.csv(f_ch, nrows = 1000, colClasses = "character")
guess<- sapply(first1000, guess_parser)
cat("\n(c) challenge.csv: types guessed from the first 1000 rows:", paste(names(guess), guess, sep = "=", collapse = ", "), "\n")
bad<- suppressWarnings(read_csv(f_ch, col_types = cols(x = col_double(), y = col_logical())))
cat("Reading with those guessed types gives", nrow(problems(bad)), "parsing problems; first three:\n")
print(as.data.frame(head(problems(bad), 3)))
cat("Non-missing y values left after the bad read:", sum(!is.na(bad$y)), "of", nrow(bad), "\n")
good<- read_csv(f_ch, col_types = cols(x = col_double(), y = col_date()))
cat("Fix 1 (readr, explicit col_types): problems =", nrow(problems(good)), "| y is",
    class(good$y), "| non-missing y =", sum(!is.na(good$y)), "\n")
ch<- read.table(f_ch, sep = ",", skip = 1, col.names = c("x", "y"), na.strings = "NA",
                colClasses = c("numeric", "Date"))
cat("Fix 2 (base R read.table with sep, skip, na.strings, colClasses):\n"); str(ch)
cat("Both fixes agree:", isTRUE(all.equal(as.data.frame(good), ch, check.attributes = FALSE)), "\n")

# (d) example.log: a web-server log read line by line
log_lines <- readLines(readr_example("example.log"))
pat<- '^(\\S+) \\S+ (\\S+) \\[([^]]+)\\] "(\\S+) (\\S+) [^"]*" (\\d{3}) (\\d+)$'
m <- regmatches(log_lines, regexec(pat, log_lines))
web_log <- as.data.frame(do.call(rbind, lapply(m, `[`, -1)))
names(web_log) <- c("ip", "user", "time", "method", "path", "status", "bytes")
web_log$time <- as.POSIXct(web_log$time, format = "%d/%b/%Y:%H:%M:%S %z", tz = "UTC")
web_log$status <- as.integer(web_log$status); web_log$bytes <- as.integer(web_log$bytes)
cat("\n(d) example.log parsed with readLines() and a regular expression:\n"); print(web_log)

# ---- Step 2: flatten the nested Star Wars lists ----
cat("\n[2] sw_people:", length(sw_people), "people, each a list of", length(sw_people[[1]]),
    "fields; sw_planets:", length(sw_planets), "planets\n")
cat("Field lengths for Luke Skywalker (films, vehicles, starships are vectors):\n")
print(lengths(sw_people[[1]]))
to_num <- function(s) {                       # "unknown" / "n/a" -> NA, "1,358" -> 1358
  s[s %in% c("unknown", "n/a", "none", "")] <- NA
  as.numeric(gsub(",", "", s))
}
field<- function(lst, name) vapply(lst, function(p) p[[name]], character(1))
people<- data.frame(
  name = field(sw_people, "name"),
  height = to_num(field(sw_people, "height")),
  mass = to_num(field(sw_people, "mass")),
  gender = field(sw_people, "gender"),
  homeworld = field(sw_people, "homeworld"),
  n_films = vapply(sw_people, function(p) length(p$films), integer(1)),
  n_vehicles = vapply(sw_people, function(p) length(p$vehicles), integer(1)),
  stringsAsFactors = FALSE)
cat("Converted text values: Jabba's mass", dQuote(sw_people[[which(people$name == "Jabba Desilijic Tiure")]]$mass, FALSE),
    "->", people$mass[people$name == "Jabba Desilijic Tiure"],
    "| 'unknown' masses -> NA:", sum(is.na(people$mass)), "\n")
planet_rows <- lapply(sw_planets, function(p)
  data.frame(planet = p$name, planet_url = p$url, climate = p$climate,
             population = to_num(p$population), diameter = to_num(p$diameter),
             n_residents = length(p$residents), stringsAsFactors = FALSE))
planets<- do.call(rbind, planet_rows)
cat("Planets flattened with lapply + do.call(rbind, ...):", nrow(planets), "rows\n")
bmi<- mapply(function(h, m) if (is.na(h) || is.na(m)) NA else m / (h / 100)^2,
             people$height, people$mass)
people$bmi <- round(bmi, 1)
cat("BMI computed with mapply over height and mass; highest:\n")
print(head(people[order(-people$bmi), c("name", "height", "mass", "bmi")], 3), row.names = FALSE)

# ---- Step 3: merge, summarise and reshape ----
sw<- merge(people, planets, by.x = "homeworld", by.y = "planet_url", all.x = TRUE)
sw$homeworld <- NULL
cat("\n[3] People merged with their home planet:", nrow(sw), "rows,", ncol(sw), "columns\n")
print(head(sw[order(sw$name), c("name", "planet", "climate", "height", "mass")], 5), row.names = FALSE)
cat("\nPeople per home planet (top 5):\n"); print(head(sort(table(sw$planet), decreasing = TRUE), 5))
cat("\naggregate(): mean height and mass by gender\n")
print(aggregate(cbind(height, mass) ~ gender, data = sw, FUN = function(v) round(mean(v), 1)))
cat("\nsplit-apply-combine: tallest person on each of the busiest planets\n")
busy<- names(which(table(sw$planet) >= 3))
tallest<- do.call(rbind, lapply(split(sw[sw$planet %in% busy, ], sw$planet[sw$planet %in% busy]),
                                function(d) d[which.max(d$height), c("planet", "name", "height")]))
print(tallest, row.names = FALSE)
long<- reshape(people[1:3, c("name", "height", "mass", "bmi")], direction = "long",
               varying = c("height", "mass", "bmi"), v.names = "value",
               timevar = "measure", times = c("height", "mass", "bmi"), idvar = "name")
cat("\nLong form (first 3 people):\n"); print(long[order(long$name), ], row.names = FALSE)
wide<- reshape(long, direction = "wide", idvar = "name", timevar = "measure")
cat("Back to wide form:\n"); print(wide, row.names = FALSE)

# ---- Step 4: an S3 class "dqreport" ----
new_dqreport <- function(x = list()) {                              # constructor
  stopifnot(is.list(x))
  structure(x, class = "dqreport")
}
validate_dqreport <- function(r) {                                  # validator
  need<- c("dataset", "n_rows", "columns")
  if (!all(need %in% names(r))) stop("dqreport needs: ", paste(need, collapse = ", "))
  if (!is.data.frame(r$columns) || r$n_rows < 0) stop("invalid dqreport")
  if (any(r$columns$pct_missing < 0 | r$columns$pct_missing > 100)) stop("pct_missing out of range")
  r
}
dq<- function(x, ...) UseMethod("dq")                              # new generic
dq.default <- function(x, ...) stop("dq() needs a data frame, not a ", class(x)[1])
dq.data.frame <- function(x, name = deparse(substitute(x)), ...) {
  cols<- data.frame(
    column = names(x),
    type = vapply(x, function(v) class(v)[1], character(1)),
    n_missing = vapply(x, function(v) sum(is.na(v)), integer(1)),
    n_unique = vapply(x, function(v) length(unique(v)), integer(1)),
    row.names = NULL, stringsAsFactors = FALSE)
  cols$pct_missing <- round(100 * cols$n_missing / max(nrow(x), 1), 1)
  validate_dqreport(new_dqreport(list(dataset = name, n_rows = nrow(x), columns = cols,
                                      duplicate_rows = sum(duplicated(x)))))
}
print.dqreport <- function(x, ...) {
  cat(sprintf("<dqreport> %s: %d rows x %d columns, %d duplicate rows, %.1f%% cells missing\n",
              x$dataset, x$n_rows, nrow(x$columns), x$duplicate_rows,
              100 * sum(x$columns$n_missing) / max(x$n_rows * nrow(x$columns), 1)))
  invisible(x)
}
summary.dqreport <- function(object, ...) {
  cat("Data quality summary for", object$dataset, "\n")
  print(object$columns, row.names = FALSE)
  worst<- object$columns[which.max(object$columns$pct_missing), ]
  cat("Column with most missing values:", worst$column, sprintf("(%.1f%%)\n", worst$pct_missing))
  invisible(object)
}
plot.dqreport <- function(x, ...) {
  pm<- setNames(x$columns$pct_missing, x$columns$column)
  barplot(pm, las = 2, col = ifelse(pm > 20, "firebrick", ifelse(pm > 0, "orange", "grey70")),
          ylab = "% missing", ylim = c(0, 100), main = paste("Missing values -", x$dataset), ...)
  abline(h = 20, lty = 2)
}
cat("\n[4] S3 class dqreport applied to every dataset read:\n")
datasets<- list(fwf_sample = fwf, epa78 = cars, challenge = ch, web_log = web_log,
                sw_people = people, sw_planets = planets, sw_merged = sw)
reports<- Map(function(d, n) dq(d, name = n), datasets, names(datasets))
invisible(lapply(reports, print))
cat("\n"); summary(reports$sw_merged)
cat("\nMethod dispatch: class =", class(reports$sw_merged),
    "| methods:", paste(sub("\\.dqreport$", "", as.character(methods(class = "dqreport"))), collapse = ", "), "\n")
res<- tryCatch(dq(1:10), error = function(e) conditionMessage(e))
cat("dq(1:10) goes to dq.default:", res, "\n")
res<- tryCatch(validate_dqreport(new_dqreport(list(dataset = "x"))), error = function(e) conditionMessage(e))
cat("Validator rejects an incomplete object:", res, "\n")
par(mfrow = c(1, 2), mar = c(7, 4, 3, 1))
plot(reports$sw_merged); plot(reports$epa78)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# ---- Step 5: RDS versus CSV ----
big<- sw[rep(seq_len(nrow(sw)), 200), ]                            # 17,400 rows for timing
csv_file <- "output/exp11_sw_merged.csv"; rds_file <- "output/exp11_sw_merged.rds"
write.csv(big, csv_file, row.names = FALSE); saveRDS(big, rds_file)
t_csv <- system.time(for (i in 1:10) back_csv <- read.csv(csv_file))["elapsed"] / 10
t_rds <- system.time(for (i in 1:10) back_rds <- readRDS(rds_file))["elapsed"] / 10
cmp<- data.frame(format = c("CSV", "RDS"),
                 size_KB = round(file.size(c(csv_file, rds_file)) / 1024, 1),
                 load_ms = round(1000 * c(t_csv, t_rds), 1),
                 types_kept = c(identical(sapply(back_csv, class), sapply(big, class)),
                                identical(back_rds, big)))
cat("\n[5] Saving", nrow(big), "rows of the merged table:\n"); print(cmp, row.names = FALSE)
saveRDS(reports, "output/exp11_dqreports.rds")
again<- readRDS("output/exp11_dqreports.rds")
cat("Reports reloaded with readRDS keep their class:", class(again$epa78), "\n")
print(again$epa78)
