drive_error <- function(status = "Client error: (404) Not Found") {
  simpleError(paste0(
    "Could not access the Google Drive resource:\n",
    "  https://drive.google.com/file/d/1nXPS3bpFUESYieNfXO25OKlZJEgqtRnD\n",
    "  (open it in a browser to confirm it exists and is shared 'Anyone with the link')\n",
    "  ",
    status
  ))
}

test_that(".isGoogleDriveAccessError recognizes access failures but not other errors", {
  expect_true(forestInputs:::.isGoogleDriveAccessError(drive_error()))
  expect_true(forestInputs:::.isGoogleDriveAccessError(simpleError("Client error: (404) Not Found")))
  expect_true(forestInputs:::.isGoogleDriveAccessError(simpleError("HTTP 403 Forbidden")))
  expect_true(forestInputs:::.isGoogleDriveAccessError(simpleError("Permission denied")))

  ## must not swallow unrelated failures and mislabel them as an access problem
  expect_false(forestInputs:::.isGoogleDriveAccessError(simpleError("cannot open connection")))
  expect_false(forestInputs:::.isGoogleDriveAccessError(simpleError("subscript out of bounds")))
  expect_false(forestInputs:::.isGoogleDriveAccessError(simpleError("non-numeric argument")))
})

test_that(".withSCANFIAccess explains an access failure and keeps the original error", {
  err <- tryCatch(
    forestInputs:::.withSCANFIAccess(
      stop(drive_error()),
      what = "the SCANFI stand age map",
      dataYear = 2020,
      dataVersion = "V2",
      urlArg = "ageURL",
      alternatives = c("KNN", "NTEMS")
    ),
    error = function(e) conditionMessage(e)
  )

  ## the guidance is wrapped for the console, so match on content not layout
  flat <- gsub("[[:space:]]+", " ", err)

  expect_match(flat, "Could not download the SCANFI stand age map (V2 2020)", fixed = TRUE)
  expect_match(flat, "from Google Drive", fixed = TRUE)
  expect_match(flat, "not a broken link", fixed = TRUE)

  ## the ways out
  expect_match(flat, "https://opendata.nfis.org/", fixed = TRUE)
  expect_match(flat, "googledrive::drive_auth()", fixed = TRUE)
  expect_match(flat, "`ageURL`", fixed = TRUE)
  expect_match(flat, 'dataSource = "KNN" or dataSource = "NTEMS"', fixed = TRUE)

  ## the underlying error is still reported, not swallowed
  expect_match(flat, "Client error: (404) Not Found", fixed = TRUE)
})

test_that(".withSCANFIAccess omits the bullets that do not apply", {
  err <- tryCatch(
    forestInputs:::.withSCANFIAccess(stop(drive_error()), what = "the SCANFI species layers"),
    error = function(e) conditionMessage(e)
  )

  ## the request-access bullet always applies; the mirror bullet only to V2, the other two not here
  expect_false(grepl("forestInputs.scanfiMirror", err, fixed = TRUE))
  expect_match(err, "https://opendata.nfis.org/", fixed = TRUE)
  expect_false(grepl("dataSource =", err, fixed = TRUE))
  expect_false(grepl("pass it via", err, fixed = TRUE))
})

test_that(".withSCANFIAccess leaves unrelated errors alone", {
  expect_error(
    forestInputs:::.withSCANFIAccess(stop("something else broke"), what = "the SCANFI stand age map"),
    "something else broke"
  )
  ## and does not add SCANFI guidance to them
  err <- tryCatch(
    forestInputs:::.withSCANFIAccess(stop("something else broke"), what = "the SCANFI stand age map"),
    error = function(e) conditionMessage(e)
  )
  expect_false(grepl("opendata.nfis.org", err, fixed = TRUE))
})

test_that(".withSCANFIAccess is transparent when it succeeds or is disabled", {
  expect_identical(forestInputs:::.withSCANFIAccess(42L, what = "x"), 42L)

  ## `enabled = FALSE` must not intercept: used by functions serving several sources
  expect_error(
    forestInputs:::.withSCANFIAccess(stop(drive_error()), what = "x", enabled = FALSE),
    "Could not access the Google Drive resource"
  )
  expect_identical(forestInputs:::.withSCANFIAccess(7L, what = "x", enabled = FALSE), 7L)
})

test_that(".withSCANFIAccess names the mirror setting that applies to a V2 Drive failure", {
  msg <- function() tryCatch(
    forestInputs:::.withSCANFIAccess(stop(drive_error()), what = "x", dataYear = 2020, dataVersion = "V2"),
    error = function(e) gsub("[[:space:]]+", " ", conditionMessage(e))
  )
  withr::local_options(list(reproducible.urlRemap = NULL, forestInputs.scanfiMirror = TRUE))
  expect_false(grepl("urlRemap|scanfiMirror", msg()))   # the mirror was on; nothing to change

  withr::local_options(list(forestInputs.scanfiMirror = FALSE))
  expect_match(msg(), "options(forestInputs.scanfiMirror = TRUE)", fixed = TRUE)

  ## a remap of the user's own: say to check it covers the file, not to turn ours on
  withr::local_options(list(reproducible.urlRemap = function(url, filename) NULL, forestInputs.scanfiMirror = TRUE))
  expect_match(msg(), "check that your reproducible.urlRemap covers this file", fixed = TRUE)
  expect_match(msg(), "from Google Drive", fixed = TRUE)
})

## No internet: the server cannot be reached. reproducible wraps a Drive failure the same way
## whether Drive refused the file or the network was down, so the two must be told apart.
connection_error <- function() simpleError(paste0(
  "Could not access the Google Drive resource:\n",
  "  https://drive.google.com/file/d/1nXPS3bpFUESYieNfXO25OKlZJEgqtRnD\n",
  "  (open it in a browser to confirm it exists and is shared 'Anyone with the link')\n",
  "  Couldn't connect to server [www.googleapis.com]"
))

test_that(".withSCANFIAccess says there is no connection when the server cannot be reached", {
  msg <- function(e) tryCatch(
    forestInputs:::.withSCANFIAccess(stop(e), what = "the SCANFI stand age map", dataYear = 2020,
                              dataVersion = "V2", urlArg = "ageURL"),
    error = function(e) gsub("[[:space:]]+", " ", conditionMessage(e))
  )
  flat <- msg(connection_error())
  expect_match(flat, "Could not download the SCANFI stand age map (V2 2020)", fixed = TRUE)
  expect_match(flat, "no internet connection", fixed = TRUE)
  expect_false(grepl("no access|not a broken link|drive_auth|request access", flat))
  expect_match(flat, "`ageURL`", fixed = TRUE)
  expect_match(flat, "Couldn't connect to server", fixed = TRUE)

  ## the mirror's own download error, with no Drive wrapper, is the same situation
  flat <- msg(simpleError(paste0(
    "Failed to perform HTTP request.\nCaused by error in `curl::curl_fetch_disk()`:\n",
    "! Couldn't connect to server [object-arbutus.alliancecan.ca]"
  )))
  expect_match(flat, "no internet connection", fixed = TRUE)
  expect_false(grepl("retry later", flat, fixed = TRUE))
})

