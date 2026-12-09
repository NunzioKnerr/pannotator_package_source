test_that("Windows drive discovery ignores shell noise and retains drive roots", {
  invocation <- NULL
  roots <- windows_drive_roots(command_runner = function(command, args, stdout, stderr, timeout) {
    invocation <<- list(command = command, args = args, stdout = stdout, stderr = stderr, timeout = timeout)
    c("C:\\", " Z:\\ ", "D:/", "", "profile error", "C:\\", "C:\\folder", "\\\\server\\share")
  })

  expect_equal(roots, c("C:" = "C:/", "Z:" = "Z:/", "D:" = "D:/"))
  expect_equal(invocation$command, "powershell.exe")
  expect_true(all(c("-NoProfile", "-NonInteractive", "-Command") %in% invocation$args))
  expect_true(any(grepl("GetLogicalDrives", invocation$args, fixed = TRUE)))
  expect_true(invocation$stdout)
  expect_false(invocation$stderr)
  expect_equal(invocation$timeout, 10)
})


test_that("Windows drive discovery accepts empty output", {
  roots <- windows_drive_roots(command_runner = function(...) character())

  expect_length(roots, 0L)
})


test_that("file picker roots include Home alongside local and mapped drives", {
  roots <- safe_shiny_roots(volume_getter = function() c("C:" = "C:/", "Z:" = "Z:/"))

  expect_equal(names(roots), c("Home", "C:", "Z:"))
  expect_true(nzchar(roots[["Home"]]))
  expect_equal(roots[["C:"]], "C:/")
  expect_equal(roots[["Z:"]], "Z:/")
})


test_that("file picker roots discard invalid entries and preserve the real Home", {
  candidates <- stats::setNames(
    c("C:/", "Z:/", "", NA_character_, "unnamed", "replacement-home"),
    c("C:", "Z:", "Empty", "Missing", "", "Home")
  )
  roots <- safe_shiny_roots(volume_getter = function() candidates)

  expect_equal(names(roots), c("Home", "C:", "Z:"))
  expect_false(identical(roots[["Home"]], "replacement-home"))
  expect_equal(unname(roots[c("C:", "Z:")]), c("C:/", "Z:/"))
})


test_that("file picker roots retain Home when discovery fails", {
  for (getter in list(
    function() stop("drive discovery unavailable"),
    function() { warning("drive discovery unavailable"); c("C:" = "C:/") },
    function() c("C:/", "Z:/")
  )) {
    roots <- safe_shiny_roots(volume_getter = getter)

    expect_equal(names(roots), "Home")
    expect_true(nzchar(roots[["Home"]]))
  }
})


test_that("load and export file selections resolve against a mapped drive root", {
  testthat::local_mocked_bindings(
    file_info = function(path) data.frame(size = rep(0, length(path))),
    .package = "shinyFiles"
  )
  roots <- safe_shiny_roots(volume_getter = function() c("Z:" = "Z:/"))
  load_selection <- shinyFiles::parseFilePaths(
    roots,
    list(root = "Z:", files = list(c("survey", "project.yaml")))
  )
  export_selection <- shinyFiles::parseSavePath(
    roots,
    list(root = "Z:", path = list("survey"), name = "project.yml", type = list("yml"))
  )

  expect_equal(as.character(load_selection$datapath), "Z:/survey/project.yaml")
  expect_equal(as.character(export_selection$datapath), "Z:/survey/project.yml")
})
