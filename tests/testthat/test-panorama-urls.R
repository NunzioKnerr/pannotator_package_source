test_that("resource path encoding preserves literal filename characters", {
  filenames <- c(
    "plain.jpg", "with space.jpg", "caf\u00e9.jpg", "a#b.jpg", "a?b.jpg",
    "100%.jpg", "a%20b.jpg", "a&b.jpg", "a=b.jpg"
  )
  expected <- c(
    "plain.jpg", "with%20space.jpg", "caf%C3%A9.jpg", "a%23b.jpg", "a%3Fb.jpg",
    "100%25.jpg", "a%2520b.jpg", "a%26b.jpg", "a%3Db.jpg"
  )

  for (i in seq_along(filenames)) {
    encoded <- encode_resource_path(paste0("folder name/", filenames[[i]]))
    expect_identical(encoded, paste0("folder%20name/", expected[[i]]))
    expect_identical(charToRaw(utils::URLdecode(encoded)),
                     charToRaw(enc2utf8(paste0("folder name/", filenames[[i]]))))
  }
})


test_that("Pannellum fragment decoding preserves the complete image HTTP URL", {
  runtime_directory <- create_runtime_temp_dir()
  on.exit(unlink(runtime_directory, recursive = TRUE), add = TRUE)
  runtime <- create_app_state(list(runtime_temp_dir = runtime_directory))
  filenames <- c(
    "plain.jpg", "with space.jpg", "caf\u00e9.jpg", "a#b.jpg", "a?b.jpg",
    "100%.jpg", "a%20b.jpg", "a&b.jpg", "a=b.jpg"
  )

  for (filename in filenames) {
    image_url <- runtime_image_url(filename, runtime)
    iframe_url <- runtime_panorama_iframe_url(filename, runtime)
    fragment <- strsplit(iframe_url, "#", fixed = TRUE)[[1L]]
    expect_identical(fragment[[1L]], "www/pannellum.htm")
    expect_length(fragment, 2L)
    parameters <- strsplit(fragment[[2L]], "&", fixed = TRUE)[[1L]]
    expect_length(parameters, 4L)
    expect_identical(parameters[-1L], c("autoLoad=true", "autoRotate=0", "ignoreGPanoXMP=true"))

    # Match parseURLParameters() in the bundled standalone Pannellum viewer.
    parsed_image_url <- utils::URLdecode(sub("^panorama=", "", parameters[[1L]]))
    expect_identical(parsed_image_url, image_url)
    expect_match(parsed_image_url, "^/temp_dir/")
    expect_false(grepl("[?#&= ]", parsed_image_url))
    decoded_filename <- utils::URLdecode(tail(strsplit(parsed_image_url, "/", fixed = TRUE)[[1L]], 1L))
    expect_identical(charToRaw(decoded_filename), charToRaw(enc2utf8(filename)))
  }
})
