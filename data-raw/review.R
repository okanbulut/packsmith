# Writes data-raw/review.csv: every package outside the official task view that
# was considered for the psychometric set, and what was decided. Needs internet.
pkgload::load_all(quiet = TRUE)
files <- fetch_all(c(
  index = paste0(cran_mirror, "/web/packages/packages.rds"),
  view = paste0(cran_mirror, "/web/views/Psychometrics.html")
))
packages <- read_cran_packages(files$index)
view <- read_task_view(files$view)
excluded <- read_exclusions()
included <- select_psychometric(packages, view, excluded$package)

phrase <- first_phrase(
  paste(packages$title, packages$description),
  c(specific_phrases, broad_phrases)
)
review <- packages[!is.na(phrase) & !packages$name %in% view, c("name", "title", "url")]
review$phrase <- phrase[match(review$name, packages$name)]
review$decision <- ifelse(
  review$name %in% included, "included",
  ifelse(review$name %in% excluded$package, "excluded by hand", "left out: broad match")
)
review$reason <- excluded$reason[match(review$name, excluded$package)]
utils::write.csv(review[order(review$decision, review$name), ],
                 "data-raw/review.csv", row.names = FALSE, na = "")
print(table(review$decision))
cat("psychometric set:", length(included), "packages\n")
cat("exclusions not on CRAN:", setdiff(excluded$package, packages$name), "\n")
