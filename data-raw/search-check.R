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
# Written on 28 December 2026, before the ranking was changed. Do not use these to choose
# weights or synonyms: they show whether a change helps questions it was not made for.
unseen <- list(
  "infit and outfit statistics for Rasch items" = c("eRm::itemfit", "TAM", "mirt::itemfit", "sirt", "iarm"),
  "local dependence Q3 statistic" = c("sirt::Q3", "TAM", "mirt", "iarm"),
  "plot the test information function" = c("mirt", "irtoys::tif", "ltm", "TestDesign", "irt"),
  "EAP ability estimates from known item parameters" = c("catR::eapEst", "irtoys::eap", "PP", "irtQ::est_score", "mirt::fscores"),
  "partial credit model" = c("eRm::PCM", "TAM", "mirt", "ltm::gpcm", "psychotools::pcmodel"),
  "nominal response model for multiple choice items" = c("mirt", "TAM", "mcIRT", "ShinyItemAnalysis", "NRMSampleSize"),
  "kernel smoothing nonparametric item response theory" = c("KernSmoothIRT"),
  "mokken scale analysis" = c("mokken"),
  "parallel analysis with polychoric correlations" = c("psych::fa.parallel", "EFA.MRFA", "random.polychor.pa", "EFAtools"),
  "bifactor model" = c("mirt::bfactor", "psych::omega", "psych::schmid", "BifactorIndicesCalculator"),
  "generalizability theory G study and D study" = c("gtheory", "gtheoryr", "DMAR"),
  "intraclass correlation for several raters" = c("irr::icc", "psych::ICC"),
  "fleiss kappa" = c("irr::kappam.fleiss"),
  "krippendorff alpha" = c("irr::kripp.alpha", "krippendorffsalpha", "icr"),
  "item difficulty and discrimination, classical item analysis" = c("CTT", "ShinyItemAnalysis", "itemanalysis", "sjPlot", "psychometric::item.exam"),
  "distractor analysis" = c("CTT", "ShinyItemAnalysis", "itemanalysis"),
  "split-half reliability" = c("psych::splitHalf", "splithalfr", "splithalf", "multicon"),
  "standard error of measurement" = c("psychometric::SE.Meas", "psychometric::SE.Est", "psych"),
  "correct a correlation for attenuation" = c("psych::correct.cor", "psychometric", "psychmeta"),
  "reliability in a multilevel factor model" = c("misty", "semTools", "multilevelTools"),
  "validate the Q-matrix of a cognitive diagnosis model" = c("GDINA::Qval", "cdmTools", "CDM", "NPCD"),
  "latent profile analysis" = c("tidyLPA", "mclust", "multilevLCA"),
  "find DIF with Rasch trees" = c("psychotree"),
  "smooth score distributions with a log-linear model before equating" = c("equate", "kequate"),
  "kernel equating" = c("kequate"),
  "chained equating with common items and nonequivalent groups" = c("equate", "kequate", "SNSequate"),
  "joint model of response times and accuracy" = c("LNIRT"),
  "tetrachoric correlations" = c("psych::tetrachoric", "polycor", "sirt::tetrachoric2"),
  "content validity ratio" = c("psychometric::CVratio"),
  "Bradley-Terry model" = c("BradleyTerry2", "psychotools::btmodel", "prefmod", "BradleyTerryScalable"),
  "multidimensional scaling" = c("smacof"),
  "person-item map" = c("eRm::plotPImap", "WrightMap"),
  "exploratory factor analysis with oblimin rotation" = c("psych::fa", "GPArotation", "EFAtools"),
  "average variance extracted and discriminant validity" = c("semTools"),
  "RMSEA and CFI of a structural equation model" = c("lavaan", "semTools"),
  "network model of questionnaire items" = c("bootnet", "qgraph", "psychonetrics", "EGAnet")
)
# Questions that name a method by its author, written on 1 January 2027 before packsmith read
# which authors a help page cites. The first set was used to choose the weight of `cited`,
# the second to confirm it.
authors_a <- list(
  "Horn's method for the number of factors" = c("psych::fa.parallel", "paran", "nFactors::parallel", "EFAtools::PARALLEL", "EFA.dimensions"),
  "Lord's chi-square for DIF" = c("difR::difLord", "difR::LordChi2"),
  "Yen's statistic for local dependence" = c("sirt::Q3", "TAM", "mirt::residuals", "measr::yens_q3", "tirt::ld_stats", "rasch::residual_correlations"),
  "Livingston and Lewis classification accuracy" = c("betafunctions"),
  "Stocking and Lord linking of item parameters" = c("equateIRT", "SNSequate::irt.link", "plink", "equateMultiple", "mirt"),
  "Lawshe's ratio for expert ratings of items" = c("psychometric::CVratio"),
  "Steiger's test for dependent correlations" = c("psych::r.test", "cocor"),
  "Samejima's model for ordered answers" = c("ltm::grm", "mirt", "TAM")
)
authors_b <- list(
  "Haebara method for linking two calibrations" = c("equateIRT", "SNSequate::irt.link", "sirt", "plink", "equateMultiple"),
  "Velicer's test for the number of components" = c("psych::vss", "EFA.dimensions", "EFAtools", "nFactors"),
  "Guttman's lower bounds to reliability" = c("psych::guttman", "Lambda4", "psych::splitHalf"),
  "Raju's area between two item curves" = c("difR::difRaju", "difR::RajuZ"),
  "Drasgow's index for aberrant response patterns" = c("PerFit::lz", "PerFit::lzpoly", "PerFit::lzstar", "sirt"),
  "van der Flier's person fit index" = c("PerFit::U3+2C+20ZU3", "PerFit::U3poly"),
  "Levine method for nonequivalent groups" = c("equate", "SNSequate"),
  "Tucker method for nonequivalent groups" = c("equate", "SNSequate"),
  "Jodoin and Gierl classification of DIF size" = c("difR"),
  "Muraki's model for polytomous items" = c("ltm::gpcm", "mirt", "TAM"),
  "Andrich's model for rating scales" = c("eRm::RSM", "psychotools::rsmodel", "mirt", "TAM"),
  "Molenaar and Sijtsma reliability estimate" = c("mokken::check.reliability"),
  "McDonald's coefficient for reliability" = c("psych::omega", "MBESS", "misty", "semTools", "coefficientalpha"),
  "Revelle's beta" = c("psych::ICLUST", "psych::iclust", "psych::omega", "psych::splitHalf"),
  "Lord and Wingersky recursion for summed scores" = c("sirt", "irtQ::lwrc", "mirt", "irtoys", "TAM", "equateIRT", "kequate")
)
rank_of <- function(query, good) {
  ids <- kb_search(query, n = 10, con = con)$id
  hit <- which(ids %in% good | split_ids(ids)$package %in% good)
  if (length(hit)) hit[1] else NA
}
ranks <- function(questions) mapply(rank_of, names(questions), questions)
summary_of <- function(r) {
  sprintf("in the top 10: %d of %d; first: %d; mean reciprocal rank %.2f",
          sum(!is.na(r)), length(r), sum(r == 1, na.rm = TRUE), mean(ifelse(is.na(r), 0, 1 / r)))
}
if (!exists("quiet_check")) {
  for (set in c("gold", "unseen", "authors_a", "authors_b")) {
    r <- ranks(get(set))
    print(data.frame(rank = r))
    cat(set, summary_of(r), "\n")
  }
}
