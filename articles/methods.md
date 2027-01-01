# Methods covered

The knowledge base sorts the functions of 587 psychometric packages by
the 120 methods below, in 17 areas. You can ask for other methods too:
packsmith then has less to build on and to compare with.

Is something missing or misplaced? [Tell
us](https://github.com/okanbulut/packsmith/issues).

## Item response theory

- Item response theory (IRT)
- Rasch model (1PL)
- Two parameter logistic (2PL)
- Three parameter logistic (3PL, 4PL)
- Graded response model (GRM)
- Partial credit model (PCM, GPCM)
- Rating scale model
- Nominal response model (NRM)
- Multidimensional IRT (MIRT, M2PL)
- Testlet model
- Mokken scaling
- Nonparametric IRT
- Many facet Rasch (MFRM)
- Explanatory IRT (LLTM)
- Item fit
- Person fit
- Ability estimation
- Item information
- Item characteristic curve
- Response time model
- Local dependence
- Wright map
- Forced choice IRT
- Unfolding model (GGUM)

## Correspondence analysis and optimal scaling

- Correspondence analysis
- Multiple correspondence analysis (MCA)
- Optimal scaling

## Factor analysis

- Exploratory factor analysis (EFA)
- Confirmatory factor analysis (CFA)
- Principal component analysis (PCA)
- Number of factors
- Factor rotation
- Bifactor model
- Factor scores
- Polychoric correlation
- Sampling adequacy (KMO)
- Factor congruence

## Structural equation models

- Structural equation model
- Path analysis
- Mediation analysis
- Latent growth model
- Measurement invariance
- SEM fit indices (RMSEA, SRMR)
- Modification indices
- Partial least squares SEM

## Multidimensional scaling

- Multidimensional scaling (MDS)
- Multidimensional unfolding
- Individual differences scaling (INDSCAL, IDIOSCAL)

## Classical test theory

- Classical item analysis (CTT)
- Item difficulty
- Item discrimination
- Distractor analysis
- Standard error of measurement (CSEM)
- Test scoring
- Attenuation correction
- Norming
- Standard setting
- Classification accuracy
- Missing item responses

## Knowledge structures

- Knowledge space theory
- Knowledge structure (BLIM)
- Item tree analysis

## Latent class and profile analysis

- Latent class analysis (LCA)
- Latent profile analysis (LPA)
- Latent transition analysis
- Mixture IRT
- Class enumeration

## Paired comparisons and rankings

- Bradley-Terry
- Thurstone scaling
- Paired comparison
- Ranking model

## Network psychometrics

- Network estimation
- Network centrality
- Network stability
- Network comparison
- Exploratory graph analysis (EGA)

## Bayesian psychometrics

- Bayesian IRT
- Bayesian SEM
- Bayesian factor analysis
- Bayesian reliability

## Differential item functioning

- Differential item functioning (DIF)
- Mantel-Haenszel DIF
- Logistic regression DIF
- SIBTEST
- Lord-Raju DIF
- Standardization DIF
- Differential test functioning (DTF)
- DIF purification

## Linking and equating

- Linear equating
- Equipercentile equating
- Kernel equating
- IRT linking
- Test equating
- Vertical scaling

## Adaptive testing

- Computerized adaptive testing (CAT)
- Item selection rule
- Item exposure
- Multistage testing (MST)
- Test assembly

## Cognitive diagnosis

- Cognitive diagnosis model (CDM, DCM)
- DINA model (DINA, DINO)
- G-DINA model (GDINA)
- Q matrix
- Attribute mastery

## Reliability

- Reliability
- Cronbach alpha (KR20)
- Coefficient omega
- Split half reliability
- Interrater agreement
- Intraclass correlation
- Generalizability theory
- IRT reliability
- Test retest reliability

## Careless responding

- Careless responding
- Long string index
- Multivariate outlier index
- Response consistency index
- Response style
- Rapid guessing
- Answer copying

## How the methods relate

packsmith knows 135 links between these methods. When it plans a
package, it uses them to look for a way to check the numbers, even if no
other package does the same.

### The same numbers in a special case

- Two parameter logistic and Rasch model, if all slopes are equal
- Three parameter logistic and two parameter logistic, if guessing is
  zero
- Graded response model and two parameter logistic, if items have two
  categories
- Partial credit model and Rasch model, if items have two categories
- Nominal response model and partial credit model, if the categories are
  scored 0, 1, 2 and so on: it is then the generalized partial credit
  model
- Explanatory IRT and Rasch model, if the items themselves are the only
  predictors
- Testlet model and bifactor model, if the specific slopes within a
  testlet are proportional to the general ones
- Attenuation correction and structural equation model, if each latent
  variable has one indicator with a known reliability: compare with the
  correlation of the latent variables
- Coefficient omega and Cronbach alpha, if all unstandardized loadings
  are equal and errors do not correlate
- Split half reliability and Cronbach alpha, if it is averaged over all
  splits into equal halves, with the Flanagan-Rulon formula
- Generalizability theory and Cronbach alpha, if the items are the only
  facet: compare the relative G coefficient with alpha
- Intraclass correlation and Cronbach alpha, if the items take the place
  of raters: compare ICC(3,k) with alpha
- Generalizability theory and intraclass correlation, if raters are the
  only facet: for one rater, the relative coefficient is ICC(3,1) and
  the absolute one ICC(2,1)
- Kernel equating and linear equating, if the bandwidth is very large
- G-DINA model and DINA model, if only mastering all required attributes
  raises the chance of a right answer
- Knowledge structure and DINA model, if the knowledge states are the
  ideal answer patterns (basic local independence model)
- Ranking model and Bradley-Terry, if each ranking has two objects
  (Plackett-Luce model)

### Nearly the same numbers in a special case

- Confirmatory factor analysis and graded response model, if the answers
  are treated as ordered categories and there is one factor
- Interrater agreement and intraclass correlation, if kappa has
  quadratic weights: compare with ICC(2,1), in a large sample
- Mantel-Haenszel DIF and Rasch model, if the Rasch model holds: compare
  the log odds ratio with the difference in item difficulty between the
  groups
- Kernel equating and equipercentile equating, if the bandwidth is small
- Linear equating and equipercentile equating, if the two score
  distributions have the same shape

### The same question, answered with different numbers

- Exploratory graph analysis and number of factors
- Optimal scaling and principal component analysis
- Partial least squares SEM and structural equation model
- Test scoring and ability estimation
- Cronbach alpha and coefficient omega
- Cronbach alpha and split half reliability
- Many facet Rasch and generalizability theory
- Measurement invariance and differential item functioning
- Rapid guessing and careless responding
- Person fit and careless responding
- Person fit and answer copying

The other links say which method is a kind of another, or a step in it.
All of them are in [one
table](https://github.com/okanbulut/packsmith/blob/main/inst/extdata/relations.csv).
