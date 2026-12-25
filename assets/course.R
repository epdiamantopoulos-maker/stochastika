# Σελίδα μαθήματος (el/course.qmd, en/course.qmd): ποια άρθρα αντιστοιχούν σε κάθε διάλεξη.
# Τα μελλοντικά άρθρα έχουν draft: true τη στιγμή του render (hide_future_posts.py),
# οπότε εμφανίζονται με την ημερομηνία τους και χωρίς σύνδεσμο.

lectures <- list(
  list(el = "Πειράματα τύχης, πιθανότητα και απαρίθμηση", en = "Random experiments, probability and counting",
       posts = c("random-experiments", "sample-spaces-events", "probability-definition", "kolmogorov-axioms",
                 "probability-approaches", "counting-principle", "permutations-arrangements", "bertrand-paradox",
                 "foundations-exercises")),
  list(el = "Συνδυασμοί, δεσμευμένη πιθανότητα και Bayes", en = "Combinations, conditional probability and Bayes",
       posts = c("combinations", "conditional-probability", "multiplication-rule", "independence",
                 "total-probability", "bayes-theorem", "monty-hall", "sensitivity-specificity",
                 "base-rate-fallacy", "roc-auc", "system-reliability", "conditional-exercises")),
  list(el = "Τυχαίες μεταβλητές", en = "Random variables",
       posts = c("random-variables", "probability-mass-function", "cumulative-distribution-function",
                 "probability-density-function", "expected-value", "law-of-large-numbers", "mode-median",
                 "variance", "skewness-kurtosis", "moment-generating-function",
                 "probability-generating-function", "rv-exercises")),
  list(el = "Δύο τυχαίες μεταβλητές και διακριτές κατανομές", en = "Two random variables and discrete distributions",
       posts = c("joint-distributions", "independent-random-variables", "conditional-expectation", "covariance",
                 "correlation-coefficient", "joint-exercises", "binomial-distribution", "binomial-practice",
                 "hypergeometric-distribution", "poisson-distribution", "poisson-limit-sum",
                 "geometric-distribution", "negative-binomial-distribution", "discrete-distributions-summary")),
  list(el = "Ομοιόμορφη και εκθετική κατανομή", en = "Uniform and exponential distributions",
       posts = c("uniform-distribution", "exponential-distribution", "memoryless-property",
                 "erlang-arrival-times", "exponential-exercises")),
  list(el = "Κανονική και άλλες συνεχείς κατανομές", en = "The normal and other continuous distributions",
       posts = c("normal-distribution", "normal-computations", "normal-approximation", "gamma-distribution",
                 "beta-distribution", "functions-of-random-variables", "inverse-transform-sampling")),
  list(el = "Επανάληψη στις Πιθανότητες", en = "Probability review",
       posts = c("review-problems-1", "review-problems-2", "review-problems-3")),
  list(el = "Περιγραφική στατιστική, δειγματοληψία και εκτίμηση", en = "Descriptive statistics, sampling and estimation",
       posts = c("frequency-tables", "arithmetic-harmonic-geometric-mean", "quartiles-boxplot",
                 "sample-variance-skewness-kurtosis", "descriptive-statistics-exercises",
                 "samples-and-statistics", "chi-square-t-f-distributions", "sampling-distribution-of-the-mean",
                 "markov-chebyshev-inequalities", "weak-strong-law-of-large-numbers", "central-limit-theorem",
                 "cauchy-heavy-tails", "limit-theorems-inference", "simulating-limit-theorems-r",
                 "limit-theorems-exercises", "statistical-models-parameters", "estimators-and-estimates",
                 "unbiased-estimators", "consistency-efficiency-bias-variance", "point-estimation-in-practice",
                 "method-of-moments", "maximum-likelihood", "maximum-likelihood-optim",
                 "confidence-intervals-meaning", "confidence-interval-mean-z-or-t",
                 "confidence-intervals-variance-proportion", "sample-size", "estimation-exercises")),
  list(el = "Έλεγχοι υποθέσεων", en = "Hypothesis testing",
       posts = c("hypothesis-testing-logic", "null-alternative-hypotheses", "type-i-ii-errors-power",
                 "test-statistic-recipe", "z-test-t-test-mean", "proportion-z-tests",
                 "variance-tests-chi-square-f", "two-sample-t-tests", "p-value")),
  list(el = "Πολλαπλοί έλεγχοι, κανονικότητα, χ², μη παραμετρικοί έλεγχοι", en = "Multiple testing, normality, chi-square, nonparametric tests",
       posts = c("p-hacking-multiple-testing", "normality-tests-qq-plot",
                 "chi-square-goodness-of-fit-independence", "nonparametric-tests-wilcoxon-mann-whitney",
                 "tests-and-confidence-intervals", "one-way-anova", "hypothesis-testing-exercises")),
  list(el = "Συσχέτιση και παλινδρόμηση", en = "Correlation and regression",
       posts = c("what-is-regression", "sample-correlation-coefficient",
                 "correlation-regression-anscombe-quartet", "least-squares-normal-equations",
                 "simple-linear-regression-r", "r-squared-residuals",
                 "regression-inference-t-f-tests", "linear-regression-matrix-form",
                 "multiple-regression-multicollinearity", "partial-correlation", "mediation-moderation",
                 "logistic-regression", "polynomial-regression-overfitting", "nonlinear-models-linearisation",
                 "nls-curve-fitting-r", "regression-exercises"))
)

course_list <- function(lang) {
  for (i in seq_along(lectures)) {
    l <- lectures[[i]]
    head <- if (lang == "el") sprintf("%dη διάλεξη: %s", i, l$el) else sprintf("Lecture %d: %s", i, l$en)
    cat(sprintf("\n## %s {#d%d}\n\n", head, i))
    for (slug in l$posts) {
      x <- readLines(file.path("posts", slug, "index.qmd"), encoding = "UTF-8")
      fm <- yaml::yaml.load(paste(x[2:(which(x == "---")[2] - 1)], collapse = "\n"))
      if (isTRUE(fm$draft)) {
        when <- format(as.Date(fm$date), "%d/%m/%Y")
        cat(sprintf("- [%s · %s %s]{.text-muted}\n", fm$title,
                    if (lang == "el") "από" else "from", when))
      } else {
        cat(sprintf("- [%s](posts/%s/index.qmd)\n", fm$title, slug))
      }
    }
  }
}
