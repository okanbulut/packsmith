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
  needs <- do.call(paste, c(
    lapply(db[c("Depends", "Imports", "LinkingTo")], function(x) {
      ifelse(is.na(x), "", x)
    }),
    sep = ","
  ))
  out <- data.frame(
    name = db$Package,
    version = db$Version,
    title = squish(db$Title),
    description = squish(db$Description),
    license = db$License,
    url = paste0("https://cran.r-project.org/package=", db$Package)
  )
  base <- base_packages()
  parts <- strsplit(needs, ",", fixed = TRUE)
  out$depends <- lapply(parts, function(x) {
    x <- trimws(sub("\\(.*", "", x))
    unique(x[nzchar(x) & !x %in% base])
  })
  out
}

empty_functions <- function() {
  fields <- c("id", "package", "name", "callable", "title", "description",
              "usage", "arguments", "value", "examples", "url")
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
