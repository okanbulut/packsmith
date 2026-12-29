read_methods <- function() {
  utils::read.csv(system.file("extdata", "methods.csv", package = "packsmith"))
}

# "mantel haenszel" also matches "Mantel-Haenszel"; "MH DIF" needs capitals.
synonym_pattern <- function(synonym) {
  acronym <- !grepl("[a-z]", synonym)
  words <- strsplit(synonym, "[ -]+")[[1]]
  words <- gsub("([^A-Za-z0-9])", "\\\\\\1", words)
  words <- gsub("\\'", "['\u2019]", words, fixed = TRUE)
  paste0(
    if (!acronym) "(?i)", "(?<![A-Za-z0-9])",
    # The hyphen comes first, or it would mean "every character from space to ...".
    paste(words, collapse = "[- \u2010\u2011\u2012\u2013]+"),
    # Whole words only for acronyms; "adaptive test" may continue as "testing".
    if (acronym) "s?(?![A-Za-z0-9])"
  )
}

# Link functions to the methods named in their title or description.
tag_methods <- function(functions, methods) {
  text <- paste0(
    functions$title, ". ",
    ifelse(is.na(functions$description), "", functions$description)
  )
  text <- gsub("[[:space:]]+", " ", text)
  links <- lapply(seq_len(nrow(methods)), function(i) {
    synonyms <- strsplit(methods$synonyms[i], "|", fixed = TRUE)[[1]]
    evidence <- rep(NA_character_, length(text))
    for (synonym in synonyms) {
      hit <- regexpr(synonym_pattern(synonym), text, perl = TRUE)
      new <- hit > 0 & is.na(evidence)
      evidence[new] <- substring(
        text[new], hit[new], hit[new] + attr(hit, "match.length")[new] - 1
      )
    }
    found <- which(!is.na(evidence))
    data.frame(
      from_id = functions$id[found],
      type = rep("implements", length(found)),
      to_id = rep(methods$name[i], length(found)),
      evidence = evidence[found]
    )
  })
  do.call(rbind, links)
}
