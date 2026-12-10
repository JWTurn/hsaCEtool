## A target command runs in the pipeline's environment, where only exported functions are
## found. Commands calling an internal function pass the tests (testthat sees internals) but
## stop the pipeline with "could not find function". This checks every function in the
## package for code that runs later, inside a target: tar_target()'s command, and the first
## argument of quote(), substitute() and bquote() (minus bquote's .() parts, which run when
## the target is built).

## Names of the functions called in an expression.
called_functions <- function(e) {
  if (!is.call(e)) {
    return(character())
  }
  h <- if (is.name(e[[1]])) as.character(e[[1]]) else character()
  if (identical(h, '.')) {
    return(character())
  }
  c(h, unlist(lapply(as.list(e)[-1], function(a) if (missing(a)) NULL else called_functions(a))))
}

## Expressions in a function body that run inside a target.
target_code <- function(e) {
  if (!is.call(e)) {
    return(list())
  }
  h <- if (is.name(e[[1]])) as.character(e[[1]]) else ''
  args <- as.list(e)[-1]
  own <- list()
  if (h == 'tar_target' && length(args) >= 2) {
    own <- list(args[[match('command', names(args), nomatch = 2)]])
  }
  if (h %in% c('quote', 'substitute', 'bquote') && length(args) >= 1) {
    own <- list(args[[1]])
  }
  c(
    own,
    unlist(lapply(args, function(a) if (missing(a)) NULL else target_code(a)), recursive = FALSE)
  )
}

test_that('target commands call only exported functions', {
  ns <- asNamespace('hsaCEtool')
  funs <- Filter(function(f) is.function(get(f, ns)), ls(ns, all.names = TRUE))
  internal <- setdiff(funs, getNamespaceExports('hsaCEtool'))
  bad <- unlist(lapply(funs, function(f) {
    u <- intersect(unlist(lapply(target_code(body(get(f, ns))), called_functions)), internal)
    if (length(u)) paste0(f, '() -> ', unique(u), '()') else NULL
  }))
  expect_equal(bad, NULL, info = 'export these, or call them outside the target command')
})

test_that('the command check finds an internal call', {
  code <- target_code(quote(list(
    tar_target(a, helper(x)),
    tar_target_raw('b', substitute(f(X), list(X = early(y)))),
    tar_target_raw('c', bquote(g(.(early2(z)))))
  )))
  expect_setequal(unlist(lapply(code, called_functions)), c('helper', 'f', 'g'))
})
