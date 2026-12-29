# Which functions of the psychometric packages do other CRAN packages call? Reads the
# source code of every package that needs one of them, and stores the calls in
# inst/extdata/function-use.csv.gz, which kb_build() adds to the knowledge base. Needs a
# built knowledge base, and downloads about 3 GB. No code of a package is run.
#
#   Rscript data-raw/function-use.R <folder for the downloads>
pkgload::load_all(quiet = TRUE)
folder <- commandArgs(TRUE)[1]
dir.create(folder, showWarnings = FALSE)

con <- kb_open()
functions <- DBI::dbGetQuery(con, "
  SELECT f.id, f.package, f.callable FROM functions f JOIN packages p ON p.name = f.package
  WHERE p.psychometric = 1 AND p.source = 'cran' AND f.callable <> ''")
DBI::dbDisconnect(con)
offered <- lapply(split(functions$callable, functions$package), function(x) {
  unique(unlist(strsplit(gsub("^\\||\\|$", "", x), "|", fixed = TRUE)))
})

in_base <- unlist(lapply(setdiff(base_packages(), "R"), getNamespaceExports))

# ---- Download ----------------------------------------------------------------

rds <- file.path(folder, "packages.rds")
if (!file.exists(rds)) curl::curl_download(paste0(cran_mirror, "/web/packages/packages.rds"), rds)
packages <- read_cran_packages(rds)
needs_one <- vapply(packages$depends, function(x) any(x %in% names(offered)), NA)
packages <- packages[needs_one | packages$name %in% names(offered), ]
files <- file.path(folder, paste0(packages$name, ".tar.gz"))
urls <- sprintf("%s/src/contrib/%s_%s.tar.gz", cran_mirror, packages$name, packages$version)
for (some in split(which(!file.exists(files)), ceiling(seq_len(sum(!file.exists(files))) / 200))) {
  got <- curl::multi_download(urls[some], files[some], progress = FALSE)
  unlink(files[some][!got$status_code %in% 200])
}

# ---- Read the code -----------------------------------------------------------

parsed <- function(file) {
  tryCatch(as.list(parse(file, keep.source = FALSE, encoding = "UTF-8")), error = function(e) list())
}
words <- function(call) vapply(as.list(call)[-1], function(x) paste(as.character(x), collapse = ""), "")
is_a <- function(e, name) is.call(e) && identical(e[[1]], as.name(name))

read_namespace <- function(file) {
  lines <- parsed(file)
  # Directives may stand in an if.
  while (any(nested <- vapply(lines, function(e) is_a(e, "if") || is_a(e, "{"), NA))) {
    lines <- c(lines[!nested], unlist(lapply(lines[nested], function(e) {
      as.list(e)[if (is_a(e, "if")) -(1:2) else -1]
    })))
  }
  of <- function(name) Filter(function(e) is_a(e, name), lines)
  from <- lapply(of("importFrom"), function(e) {
    w <- words(e)
    if (length(w) > 1) stats::setNames(paste0(w[1], "::", w[-1]), w[-1])
  })
  # import(stats, except = c(...)) names more than packages.
  whole <- unlist(lapply(of("import"), function(e) words(e[!names(e) %in% "except"])))
  # Names that stand for a function of another package. Where all of it is imported, a name
  # that R itself has, such as plot, may well mean R's own.
  list(names = c(unlist(from), unlist(lapply(intersect(whole, names(offered)), function(p) {
    known <- setdiff(offered[[p]], in_base)
    stats::setNames(paste0(p, "::", known), known)
  }))))
}

# For every top-level piece of code in a file: the name it defines, the names it calls or
# hands over, and what it takes with `::`. A name that the code itself assigns, or gets as
# an argument, is a variable, unless it is called: `alpha(x)`.
read_code_file <- function(file) {
  code <- tryCatch(parse(file, keep.source = TRUE, encoding = "UTF-8"), error = function(e) NULL)
  if (length(code) == 0) return(list())
  at <- function(line, column) line * 1e5 + column
  starts <- vapply(attr(code, "srcref"), function(r) at(r[1], r[5]), 0)
  t <- utils::getParseData(code)
  t <- t[t$terminal & t$token != "COMMENT", c("line1", "col1", "token", "text")]
  t <- t[order(t$line1, t$col1), ]
  before <- c("", utils::head(t$token, -1))
  after <- c(utils::tail(t$token, -1), "")
  inside <- before %in% c("'$'", "'@'")
  spaced <- before %in% c("NS_GET", "NS_GET_INT")
  assigned <- t$token == "SYMBOL" & (after %in% c("LEFT_ASSIGN", "EQ_ASSIGN") | before == "RIGHT_ASSIGN")
  role <- ifelse(inside, "", ifelse(
    t$token == "SYMBOL_PACKAGE", "other", ifelse(
      t$token == "SYMBOL_FUNCTION_CALL" & !spaced, "called", ifelse(
        t$token == "SYMBOL_FORMALS" | assigned, "own", ifelse(
          t$token == "SYMBOL" & !spaced, "name", "")))))
  text <- gsub("`", "", t$text, fixed = TRUE)
  package <- which(role == "other")
  text[package] <- paste0(text[package], "::", text[package + 2])
  piece <- factor(findInterval(at(t$line1, t$col1), starts), seq_along(code))
  words <- function(which) split(text[role == which], piece[role == which])
  own <- words("own")
  Map(function(e, called, name, own, other) {
    defines <- if ((is_a(e, "<-") || is_a(e, "=")) && (is.symbol(e[[2]]) || is.character(e[[2]]))) {
      as.character(e[[2]])
    } else ""
    list(
      defines = defines, called = unique(called),
      names = unique(c(called, setdiff(name, own))), other = unique(other)
    )
  }, as.list(code), words("called"), words("name"), own, words("other"))
}

read_calls <- function(tarball) {
  package <- sub("\\.tar\\.gz$", "", basename(tarball))
  dir <- tempfile("source")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  system2("tar", c("-xzf", shQuote(tarball), "-C", shQuote(dir), "--wildcards", "'*/NAMESPACE'", "'*/R/*'"),
          stdout = FALSE, stderr = FALSE)
  space <- read_namespace(file.path(dir, package, "NAMESPACE"))
  seen <- unlist(lapply(
    list.files(file.path(dir, package, "R"), "[.][RrSsq]$", full.names = TRUE, recursive = TRUE), read_code_file
  ), recursive = FALSE)
  name_of <- vapply(seen, function(x) x$defines, "")
  own <- unique(name_of[nzchar(name_of)])
  outside <- function(which) lapply(seen, function(x) {
    imported <- intersect(x[[which]], setdiff(names(space$names), own))
    ids <- unique(c(x$other, unname(space$names[imported])))
    part <- strsplit(ids, "::", fixed = TRUE)
    ids[vapply(part, function(p) length(p) == 2 && p[1] != package && p[2] %in% offered[[p[1]]], NA)]
  })
  all <- unique(unlist(outside("names")))
  if (length(all) == 0) return(NULL)

  # For the packages in the knowledge base also: which of their functions, directly or
  # through functions of their own? Only what is really called counts here, because
  # packsmith refuses to compare a function with one that calls it.
  by <- character()
  if (package %in% names(offered)) {
    inside <- lapply(seen, function(x) intersect(x$called, own))
    calls <- outside("called")
    reach <- function(name) {
      done <- character()
      while (length(open <- setdiff(name, done))) {
        done <- c(done, open)
        name <- unique(c(name, unlist(inside[name_of %in% open])))
      }
      unique(unlist(calls[name_of %in% done]))
    }
    for (f in intersect(offered[[package]], own)) by <- c(by, stats::setNames(reach(f), rep(f, length(reach(f)))))
  }
  rbind(
    data.frame(from = package, to = all),
    if (length(by)) data.frame(from = paste0(package, "::", names(by)), to = unname(by))
  )
}

if (!exists("only_functions")) {
  files <- files[file.exists(files)]
  calls <- parallel::mclapply(files, function(f) tryCatch(read_calls(f), error = function(e) {
    data.frame(from = "failed", to = paste(basename(f), conditionMessage(e)))
  }), mc.cores = 3, mc.preschedule = FALSE)
  calls <- do.call(rbind, calls)
  failed <- calls$from == "failed"
  if (any(failed)) print(calls$to[failed])
  calls <- calls[!failed, ]
  calls <- calls[order(calls$from, calls$to, method = "radix"), ]
  out <- gzfile("inst/extdata/function-use.csv.gz", "w")
  utils::write.csv(calls, out, row.names = FALSE, quote = FALSE)
  close(out)
  cat(nrow(calls), "links from", length(files), "packages,", sum(!grepl("::", calls$from)), "of them for whole packages\n")
}
