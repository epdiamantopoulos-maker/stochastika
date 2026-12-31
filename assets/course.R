# Σελίδες μαθημάτων (el|en: courses, course, stochastic-processes, time-series).
# Ποια άρθρα ανήκουν σε κάθε διάλεξη ή ενότητα ορίζεται στο assets/courses.json,
# που το διαβάζει και το _scripts/series_links.py.
# Τα μελλοντικά άρθρα έχουν draft: true τη στιγμή του render (hide_future_posts.py),
# οπότε εμφανίζονται με την ημερομηνία τους και χωρίς σύνδεσμο.

courses <- jsonlite::fromJSON("../assets/courses.json", simplifyVector = FALSE)

post_meta <- function(slug) {
  x <- readLines(file.path("posts", slug, "index.qmd"), encoding = "UTF-8")
  yaml::yaml.load(paste(x[2:(which(x == "---")[2] - 1)], collapse = "\n"))
}

post_item <- function(slug, lang) {
  fm <- post_meta(slug)
  if (isTRUE(fm$draft)) {
    sprintf("- [%s · %s %s]{.text-muted}\n", fm$title, if (lang == "el") "από" else "from",
            format(as.Date(fm$date), "%d/%m/%Y"))
  } else {
    sprintf("- [%s](posts/%s/index.qmd)\n", fm$title, slug)
  }
}

# «12 από τα 58 άρθρα έχουν δημοσιευτεί»
progress <- function(course, lang) {
  slugs <- unlist(lapply(course$units, `[[`, "posts"))
  out <- sum(!vapply(slugs, function(s) isTRUE(post_meta(s)$draft), NA))
  n <- length(slugs)
  if (out == n) return(if (lang == "el") sprintf("%d άρθρα", n) else sprintf("%d posts", n))
  if (lang == "el") sprintf("%d άρθρα, δημοσιευμένα έως τώρα: %d", n, out)
  else sprintf("%d posts, published so far: %d", n, out)
}

course_list <- function(lang, page = "course") {
  course <- Filter(function(x) x$page == page, courses)[[1]]
  cat(sprintf("\n%s\n\n", progress(course, lang)))
  if (length(course$before)) {
    cat(if (lang == "el") "\n## Χρήσιμα πριν ξεκινήσετε {#before}\n\n" else "\n## Useful before you start {#before}\n\n")
    for (slug in course$before) cat(post_item(slug, lang))
  }
  for (i in seq_along(course$units)) {
    u <- course$units[[i]]
    cat(sprintf("\n## %s: %s {#%s%d}\n\n", sprintf(course[[paste0("unit_", lang)]], i), u[[lang]], course$anchor, i))
    cat(u[[paste0("intro_", lang)]], "\n\n")
    for (slug in u$posts) cat(post_item(slug, lang))
  }
}

course_index <- function(lang) {
  for (course in courses) {
    cat(sprintf("\n## [%s](%s.qmd)\n\n", course[[paste0("title_", lang)]], course$page))
    cat(course[[paste0("about_", lang)]], "\n\n")
    cat(sprintf("[%s]{.text-muted}\n\n", progress(course, lang)))
    for (i in seq_along(course$units))
      cat(sprintf("%d. [%s](%s.qmd#%s%d)\n", i, course$units[[i]][[lang]], course$page, course$anchor, i))
  }
}
