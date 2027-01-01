cran_mirror <- "https://cloud.r-project.org"

squish <- function(x) {
  x <- trimws(gsub("[[:space:]]+", " ", x))
  x[!nzchar(x)] <- NA_character_
  x
}

base_packages <- function() {
  c("R", rownames(utils::installed.packages(priority = "base")))
}

# Read CRAN's own package database (web/packages/packages.rds).
read_cran_packages <- function(rds) {
  db <- as.data.frame(readRDS(rds))
  db <- db[!duplicated(db$Package), ]
  column <- function(name) {
    x <- db[[name]] %||% rep(NA_character_, nrow(db))
    ifelse(is.na(x), "", x)
  }
  out <- data.frame(
    name = db$Package,
    version = db$Version,
    title = squish(db$Title),
    description = squish(db$Description),
    license = db$License,
    url = paste0("https://cran.r-project.org/package=", db$Package)
  )
  # What a package needs to run, with the version it asks for, and to be compiled.
  needs <- read_needs(paste(column("Depends"), column("Imports"), sep = ","))
  out$depends <- lapply(needs, function(x) x$name)
  out$minimum <- lapply(needs, function(x) x$version)
  out$links <- lapply(read_needs(column("LinkingTo")), function(x) x$name)
  r <- regmatches(db$Depends, regexec("(?:^|[,[:space:]])R *\\(>=? *([0-9.-]+)", db$Depends))
  out$needs_r <- vapply(r, function(x) if (length(x) == 2) x[2] else NA_character_, "")
  out$system <- squish(column("SystemRequirements"))
  out
}

# "mirt, psych (>= 2.0)" as names and versions, without R and its own packages.
read_needs <- function(text) {
  parts <- strsplit(text, ",", fixed = TRUE)
  from <- factor(rep(seq_along(parts), lengths(parts)), seq_along(parts))
  one <- squish(unlist(parts))
  name <- sub(" ?\\(.*", "", one)
  version <- ifelse(grepl("(", one, fixed = TRUE), sub(".*\\( ?(.*?) ?\\).*", "\\1", one), NA)
  keep <- !is.na(name) & !name %in% base_packages() & !duplicated(data.frame(from, name))
  Map(
    function(name, version) list(name = name, version = version),
    unname(split(name[keep], from[keep])), unname(split(as.character(version[keep]), from[keep]))
  )
}

empty_functions <- function() {
  fields <- c("id", "package", "name", "callable", "title", "description",
              "usage", "arguments", "value", "examples", "cited", "url")
  as.data.frame(stats::setNames(rep(list(character()), length(fields)), fields))
}

# Names that appear as calls in the usage, such as "|fit_rasch|plot_rasch|".
callable_names <- function(aliases, usage) {
  if (is.na(usage)) return("")
  escaped <- gsub("([^A-Za-z0-9_])", "\\\\\\1", aliases)
  used <- vapply(escaped, function(name) {
    grepl(paste0("(^|[^A-Za-z0-9._])", name, "\\("), usage)
  }, logical(1))
  if (!any(used)) return("")
  paste0("|", paste(unique(aliases[used]), collapse = "|"), "|")
}

# Surnames of the authors that a help page cites. Many tests go by the name of their author,
# which often stands only there. References are written as "Yen, W. M. (1984)", "Yen WM" or
# "W. M. Yen", and the text has names in front of a year.
cited_names <- function(details, references) {
  found <- function(pattern, text) {
    if (is.na(text)) return(character())
    regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]
  }
  name <- "\\p{Lu}[\\p{L}'\u2019-]*\\p{Ll}"
  initials <- "(?:\\p{Lu}\\.?[ -]?){1,4}(?!\\p{L})"
  several <- paste0(name, "(?:(?:,? (?:and|&) |, )", name, ")*")
  out <- c(
    found(paste0("(?<!\\p{L})", name, "(?!\\p{L})(?=,? ", initials, ")"), references),
    found(paste0("(?:\\p{Lu}\\.[ -]?)\\K", name, "(?!\\p{L})"), references),
    unlist(lapply(
      found(paste0(several, "(?: et al\\.?)?,? \\(?(?:1[89]|20)\\d\\d"), details), found, pattern = name
    ))
  )
  out <- unique(sub("['\u2019]s$", "", out))
  # Publishers' towns and other words that look the same.
  out <- setdiff(out, c(
    "Mahwah", "Hillsdale", "Hoboken", "Princeton", "York", "Series", "Report", "Using",
    "Fourth", "The", "In", month.name
  ))
  if (length(out)) paste(out, collapse = " ") else NA_character_
}

read_arguments <- function(nodes) {
  rows <- xml2::xml_find_all(nodes, "./tr | ./tbody/tr")
  if (length(rows) == 0) return(NA_character_)
  names <- squish(xml2::xml_text(xml2::xml_find_first(rows, "./td[1]")))
  text <- squish(xml2::xml_text(xml2::xml_find_first(rows, "./td[2]")))
  keep <- !is.na(names)
  text[is.na(text)] <- ""
  as.character(jsonlite::toJSON(
    stats::setNames(as.list(text[keep]), names[keep]),
    auto_unbox = TRUE
  ))
}

# Read CRAN's one-page HTML manual for a package. Topics are h2 elements with
# an id; each topic's sections are the h3 elements up to the next topic.
read_help_page <- function(html, package) {
  page <- xml2::read_html(html, encoding = "UTF-8")
  first <- xml2::xml_find_first(page, "//h2[@id]")
  if (is.na(first)) return(empty_functions())

  nodes <- xml2::xml_children(xml2::xml_parent(first))
  tag <- xml2::xml_name(nodes)
  id <- xml2::xml_attr(nodes, "id")
  topic <- cumsum(tag == "h2" & !is.na(id))
  text <- xml2::xml_text(nodes)

  rows <- lapply(seq_len(max(topic)), function(i) {
    at <- which(topic == i)
    section <- cumsum(tag[at] == "h3")
    headings <- squish(text[at][tag[at] == "h3"])
    body <- function(heading) {
      which_section <- match(heading, headings)
      if (is.na(which_section)) return(integer())
      at[section == which_section & tag[at] != "h3"]
    }
    prose <- function(heading) squish(paste(text[body(heading)], collapse = " "))
    code <- function(heading) {
      x <- trimws(paste(text[body(heading)], collapse = "\n"))
      if (nzchar(x)) x else NA_character_
    }
    spans <- id[at][tag[at] == "span"]
    aliases <- sub("^topic\\+", "", spans[startsWith(spans, "topic+")])
    name <- id[at[1]]
    usage <- code("Usage")
    data.frame(
      id = paste0(package, "::", name),
      package = package,
      name = name,
      callable = callable_names(utils::URLdecode(unique(c(name, aliases))), usage),
      title = squish(text[at[1]]),
      description = prose("Description"),
      usage = usage,
      arguments = read_arguments(nodes[body("Arguments")]),
      value = prose("Value"),
      examples = code("Examples"),
      cited = cited_names(prose("Details"), prose("References")),
      url = sprintf(
        "https://cran.r-project.org/web/packages/%s/refman/%s.html#%s",
        package, package, name
      )
    )
  })
  do.call(rbind, rows)
}

# Phrases specific enough to signal a psychometric package wherever they appear.
specific_phrases <- c(
  "psychometric", "item response", "IRT\\b", "rasch\\b",
  "differential item functioning", "classical test theory", "item analysis",
  "measurement invariance", "measurement equivalence", "cognitive diagnos",
  "diagnostic classification", "adaptive test", "test equating",
  "score equating", "latent trait", "latent profile", "careless respon",
  "response style", "likert", "knowledge space", "knowledge structure",
  "generalizability theory", "inter-?rater", "cronbach", "test reliability",
  "scale reliability", "reliability coefficient", "standard setting",
  "test scor"
)

# Phrases that many other fields use too, so they only count in a title.
broad_phrases <- c(
  "factor analy", "structural equation", "latent variable", "latent class",
  "questionnaire", "paired comparison", "response time model"
)

first_phrase <- function(text, phrases) {
  found <- regmatches(text, regexpr(
    paste0("\\b(", paste(phrases, collapse = "|"), ")"), text,
    ignore.case = TRUE
  ), invert = NA)
  vapply(found, function(x) if (length(x) == 3) tolower(x[2]) else NA_character_, "")
}

# The phrase that puts each package in the psychometric set, or NA.
psychometric_match <- function(packages) {
  specific <- first_phrase(
    paste(packages$title, packages$description), specific_phrases
  )
  ifelse(
    is.na(specific), first_phrase(packages$title, broad_phrases), specific
  )
}

select_psychometric <- function(packages, task_view, exclude) {
  matched <- packages$name[!is.na(psychometric_match(packages))]
  wanted <- union(intersect(task_view, packages$name), matched)
  setdiff(wanted, exclude)
}

read_exclusions <- function() {
  utils::read.csv(system.file("extdata", "exclude.csv", package = "packsmith"))
}

read_task_view <- function(html) {
  links <- xml2::xml_attr(
    xml2::xml_find_all(xml2::read_html(html), "//a[@href]"), "href"
  )
  found <- regmatches(links, regexec("packages/([A-Za-z0-9.]+)/index\\.html$", links))
  unique(unlist(lapply(found, `[`, 2)))
}

# Download several files at once, politely. Returns the paths of the downloads.
fetch_all <- function(urls, max_active = 6) {
  if (is.null(names(urls))) names(urls) <- urls
  dir <- tempfile("fetch")
  dir.create(dir)
  files <- file.path(dir, seq_along(urls))
  for (batch in split(seq_along(urls), ceiling(seq_along(urls) / max_active))) {
    # A failed download is only a warning when several run at once; an error
    # when it is the only one. Either way the file is missing afterwards.
    try(suppressWarnings(utils::download.file(
      urls[batch], files[batch], method = "libcurl", quiet = TRUE, mode = "wb"
    )), silent = TRUE)
  }
  ok <- file.exists(files) & file.size(files) > 0
  if (any(!ok)) {
    cli::cli_inform(c("!" = "Could not download {names(urls)[!ok]}."))
  }
  out <- as.list(files)
  names(out) <- names(urls)
  out[!ok] <- list(NULL)
  out
}
