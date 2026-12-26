# Scores the search against questions with known good answers, on the real
# knowledge base. Run after changing the weights or the methods list.
pkgload::load_all(quiet = TRUE)
con <- kb_open()
gold <- list(
  "differential item functioning" = c("difR", "lordif", "mirt::DIF"),
  "mantel-haenszel dif" = c("difR"),
  "detect careless respondents with long strings" = c("careless"),
  "flag outliers with mahalanobis distance" = c("careless::mahad", "psych::outlier"),
  "coefficient omega with confidence intervals" = c("psych::omega", "MBESS", "misty::item.omega"),
  "cronbach's alpha" = c("psych::alpha", "ltm::cronbach.alpha", "CTT"),
  "fit a Rasch model" = c("eRm::RM", "TAM", "ltm::rasch", "mirt"),
  "two parameter logistic model" = c("ltm::ltm", "mirt", "TAM", "irtoys", "tirt", "sirt"),
  "graded response model" = c("ltm::grm", "mirt"),
  "equipercentile equating of two test forms" = c("equate::equate", "SNSequate", "kequate"),
  "linear equating" = c("equate", "SNSequate"),
  "how many factors should I keep" = c("psych::fa.parallel", "EFAtools", "psych::nfactors", "nFactors"),
  "confirmatory factor analysis" = c("lavaan::cfa"),
  "measurement invariance testing" = c("semTools", "sirt", "equateMultiple", "lavaan"),
  "cohen kappa two raters" = c("irr::kappa2", "psych::cohen.kappa"),
  "computerized adaptive test simulation" = c("catR", "mirtCAT", "catIrt", "TestDesign", "irt"),
  "DINA model" = c("CDM", "GDINA"),
  "latent class analysis" = c("poLCA", "randomLCA", "LCAvarsel", "poLCAParallel", "multilevLCA"),
  "score multiple choice test with answer key" = c("psych::score.multiple.choice", "CTT::score", "irtoys::sco"),
  "polychoric correlation matrix" = c("psych", "polycor", "lavaan::lavCor"),
  "wright map" = c("WrightMap", "TAM", "eRm"),
  "person fit statistics" = c("PerFit", "mirt::personfit", "eRm", "sirt")
)
rank_of <- function(query, good) {
  ids <- kb_search(query, n = 10, con = con)$id
  hit <- which(ids %in% good | split_ids(ids)$package %in% good)
  if (length(hit)) hit[1] else NA
}
ranks <- function() mapply(rank_of, names(gold), gold)
if (!exists("quiet_check")) {
  r <- ranks()
  print(data.frame(rank = r))
  cat(sprintf("found in top 10: %d of %d; mean reciprocal rank %.2f\n",
              sum(!is.na(r)), length(r), mean(ifelse(is.na(r), 0, 1 / r))))
}
