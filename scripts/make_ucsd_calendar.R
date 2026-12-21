# Reads UCSD's academic calendar pages and writes ucsd_calendar.js: the first day
# of instruction of every fall, winter and spring quarter UCSD has published.
# index.html uses that list to open the current week of the quarter.
# Run from the mgt100_gh folder: Rscript scripts/make_ucsd_calendar.R
# On GitHub, .github/workflows/update-ucsd-calendar.yml runs the repo's copy of this script on the 1st
# of each month and commits ucsd_calendar.js when the quarters change. Keep the 2 copies identical.

library(tidyverse)
library(rvest)

calendar_dir <- "https://blink.ucsd.edu/instructors/resources/academic/calendars/"
out_file <- "ucsd_calendar.js"

# The index page links one page per academic year, named by its fall year (2026.html is 2026-27)
years <- read_html(paste0(calendar_dir, "index.html")) |>
  html_elements("a") |>
  html_attr("href") |>
  str_extract("(\\d{4})\\.html$", group = 1) |>
  as.integer() |>
  unique() |>
  sort()
years <- years[!is.na(years) & years >= year(today()) - 1]

# Each year's page has one table. A heading row such as "Winter 2027" starts a quarter,
# and the row "Instruction begins" holds a date such as "Monday, January 4" without a year.
read_year <- function(y) {
  rows <- read_html(paste0(calendar_dir, y, ".html")) |>
    html_element("table.styled") |>
    html_elements("tr")
  cells <- map(rows, \(r) r |> html_elements("th, td") |> html_text2())
  tibble(label = map_chr(cells, 1, .default = NA), date_text = map_chr(cells, 2, .default = NA)) |>
    mutate(quarter = if_else(str_detect(label, "^(Fall|Winter|Spring) \\d{4}$"), label, NA)) |>
    fill(quarter) |>
    filter(label == "Instruction begins") |>
    mutate(
      instruction_begins = mdy(paste(str_remove(date_text, "^\\w+, "), str_extract(quarter, "\\d{4}"))),
      weekday_matches = wday(instruction_begins, label = TRUE, abbr = FALSE) == str_extract(date_text, "^\\w+")
    )
}

quarters <- map(years, read_year) |> list_rbind()
print(quarters, n = Inf)

# Each page gives the weekday beside the date, so a wrong year would show up here
stopifnot(nrow(quarters) == 3 * length(years), all(quarters$weekday_matches))

# Stop before overwriting the file if a quarter that has not started yet would drop out of it
if (file.exists(out_file)) {
  listed <- read_lines(out_file) |> str_match('quarter: "(.+)", instruction_begins: "(.+)"')
  not_started <- listed[!is.na(listed[, 1]) & ymd(listed[, 3]) > today(), 2]
  stopifnot(all(not_started %in% quarters$quarter))
}

c(
  "// First day of instruction of each UCSD quarter. index.html uses this list to open the current week.",
  paste0("// Written ", today(), " by scripts/make_ucsd_calendar.R from the pages listed at ", calendar_dir, "index.html"),
  "var UCSD_QUARTERS = [",
  paste0('  {quarter: "', quarters$quarter, '", instruction_begins: "', quarters$instruction_begins, '"}', collapse = ",\n"),
  "];"
) |>
  write_lines(out_file)
