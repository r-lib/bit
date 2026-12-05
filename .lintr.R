linters = all_linters(
  packages = "lintr",
  infix_spaces_linter(exclude_operators = c("EQ_SUB", "EQ_FORMALS")),
  line_length_linter(100L),
  # TODO(org/repo#000) or TODO(#000) allowed as canonical TODO comments.
  todo_comment_linter(except_regex = "TODO\\((?:[a-zA-Z0-9-]+/[a-zA-Z0-9._-]+)?#[0-9]+\\)"),
  commented_code_linter = NULL,
  condition_call_linter = NULL,
  cyclocomp_linter(25L),
  nonportable_path_linter = NULL,
  object_name_linter = NULL,
  assignment_linter(operator = c("<-", "=")),
  # Will be allow_scoped=TRUE
  implicit_assignment_linter = NULL,
  implicit_integer_linter = NULL,
  library_call_linter = NULL
)

exclusions = list(
  "tests/testthat.R",
  "tests/ff_tests.R" = list(undesirable_function_linter = 3L),
  "vignettes/*.Rmd" = list(undesirable_function_linter = Inf)
)
