# The path of an article, such as "design-notes". The built package has no articles, so a test
# of one skips there. The repository has the file .Rbuildignore, and a missing article is an
# error in it.
article_path <- function(name) {
  if (!file.exists(test_path("../../.Rbuildignore"))) {
    skip("the articles are not in the built package")
  }
  file <- test_path("../../vignettes/articles", paste0(name, ".Rmd"))
  if (!file.exists(file)) {
    stop("The article ", file, " is absent.", call. = FALSE)
  }
  return(file)
}

read_article <- function(name) {
  return(readLines(article_path(name), encoding = "UTF-8"))
}
