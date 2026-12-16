test_that("coordination functions and S4 methods avoid private antitrust access", {
  ns <- asNamespace("coordination")
  functions <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  # S4 method bodies live in separate dispatch tables.
  for (generic in as.character(methods::getGenerics(where = ns))) {
    registered <- methods::findMethods(generic, where = ns)
    for (sig in names(registered)) {
      functions[[paste(generic, sig)]] <- registered[[sig]]
    }
  }
  expect_true("calcPrices StackelbergLogit" %in% names(functions))
  code <- vapply(functions, function(f) paste(deparse(f), collapse = "\n"), character(1))
  hits <- grep("antitrust:::|getFromNamespace\\(|asNamespace\\(\"antitrust\"\\)", code)
  expect_identical(names(code)[hits], character())
})

test_that("all antitrust imports name public functions, methods or classes", {
  path <- getNamespaceInfo(asNamespace("coordination"), "path")
  spec <- parseNamespaceFile(basename(path), dirname(path))
  imported <- function(entries) {
    from_parent <- Filter(function(entry) identical(entry[[1L]], "antitrust"), entries)
    unlist(lapply(from_parent, `[[`, 2L), use.names = FALSE)
  }
  functions <- imported(spec$imports)
  generics <- imported(spec$importMethods)
  classes <- imported(spec$importClasses)
  expect_true("checkEquilibrium" %in% functions)
  expect_true("simulate" %in% generics)
  expect_true("Logit" %in% classes)
  exported <- getNamespaceExports("antitrust")
  expect_identical(setdiff(c(functions, generics), exported), character())
  class_names <- vapply(classes, methods::classMetaName, character(1))
  expect_identical(setdiff(class_names, exported), character())
})

test_that("antitrust package itself does not depend on coordination", {
  desc <- utils::packageDescription("antitrust")
  deps <- c(desc$Depends, desc$Imports, desc$Suggests)
  deps <- unlist(strsplit(paste(deps, collapse = ","), ","))
  deps <- trimws(gsub("\\(.*\\)", "", deps))
  expect_false("coordination" %in% deps)
})
