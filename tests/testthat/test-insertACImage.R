test_that("unavailable ExifTool is initialized only once per R session", {
  attempts <- 0L
  reader_env <- new.env(parent = asNamespace("AquaCache"))
  reader_env$requireNamespace <- function(package, quietly) {
    expect_identical(package, "exifr")
    attempts <<- attempts + 1L
    FALSE
  }
  available <- AquaCache:::ac_image_exif_available
  environment(available) <- new.env(parent = reader_env)
  environment(available)$available <- NULL
  reader_env$ac_image_exif_available <- available
  read_metadata <- AquaCache::readACImageMetadata
  environment(read_metadata) <- reader_env

  path <- tempfile(fileext = ".jpg")
  on.exit(unlink(path), add = TRUE)
  writeBin(as.raw(c(0xff, 0xd8)), path)
  expect_true(read_metadata(path)$exif_read_failed)
  expect_true(read_metadata(path)$exif_read_failed)
  expect_identical(attempts, 1L)
})

test_that("insertACImage keeps a camera coordinate pair with a linked location", {
  inserts <- list()
  local_mocked_bindings(
    dbGetQuery = function(con, statement, params, ...) {
      if (grepl("FROM files.image_types", statement, fixed = TRUE)) {
        return(data.frame(image_type_id = 1L))
      }
      if (grepl("FROM public.locations", statement, fixed = TRUE)) {
        return(data.frame(
          location_id = 21L,
          latitude = 60,
          longitude = -135,
          conversion_m = 650
        ))
      }
      if (grepl("INSERT INTO files.images", statement, fixed = TRUE)) {
        inserts[[length(inserts) + 1L]] <<- params
        return(data.frame(image_id = 31L))
      }
      stop("Unexpected image query: ", statement)
    },
    dbExecute = function(...) 1L,
    .package = "DBI"
  )
  local_mocked_bindings(
    dbTransBegin = function(...) FALSE,
    .package = "AquaCache"
  )

  path <- tempfile(fileext = ".jpg")
  on.exit(unlink(path), add = TRUE)
  writeBin(as.raw(c(0xff, 0xd8)), path)
  datetime <- as.POSIXct("2026-11-25 18:30:40", tz = "UTC")
  expect_identical(
    insertACImage(
      path,
      datetime,
      1L,
      location = 21L,
      latitude = 60.2,
      longitude = -135.3,
      azimuth_true = 271.5,
      elevation_msl = -15,
      con = DBI::ANSI(),
      return_id = TRUE
    ),
    31L
  )
  expect_identical(
    inserts[[1]][c(2, 6:8, 15:17)],
    list(datetime, 21L, 60.2, -135.3, 271.5, NA_real_, -15)
  )

  expect_true(insertACImage(
    path,
    datetime,
    1L,
    location = 21L,
    latitude = 60.2,
    longitude = NA_real_,
    con = DBI::ANSI()
  ))
  expect_identical(inserts[[2]][c(6:8, 17)], list(21L, 60, -135, 650))
  expect_identical(inserts[[1]][[19]], "manual")
  expect_identical(inserts[[2]][[19]], "location")

  metadata <- readACImageMetadata(tempfile())
  metadata$datetime <- datetime
  metadata$latitude <- 60.2
  metadata$longitude <- -135.3
  metadata$camera_make <- "Test camera"
  local_mocked_bindings(
    readACImageMetadata = function(paths) {
      expect_identical(paths, path)
      metadata
    },
    .package = "AquaCache"
  )
  expect_true(insertACImage(path, image_type = 1L, con = DBI::ANSI()))
  expect_identical(
    inserts[[3]][c(2, 6:8, 19:20)],
    list(datetime, NA_integer_, 60.2, -135.3, "exif", "Test camera")
  )
})

test_that("insertACImage binds quote-containing descriptions and tags", {
  skip_if(tolower(Sys.getenv("aquacacheName")) != "testdb")
  con <- connect_test()
  on.exit(cleanup_postgres_session(con), add = TRUE)
  DBI::dbBegin(con)

  image_type <- DBI::dbGetQuery(
    con,
    "SELECT image_type_id FROM files.image_types ORDER BY image_type_id LIMIT 1"
  )$image_type_id[[1]]
  path <- tempfile(fileext = ".png")
  writeBin(
    c(as.raw(c(137, 80, 78, 71)), charToRaw(as.character(Sys.time()))),
    path
  )
  on.exit(unlink(path), add = TRUE)

  expect_true(insertACImage(
    object = path,
    datetime = as.POSIXct(Sys.time(), tz = "UTC"),
    image_type = image_type,
    description = "Image description with apostrophe's text",
    tags = c("tag's", "tag,comma"),
    latitude = 60,
    longitude = -135,
    con = con
  ))
  saved <- DBI::dbGetQuery(
    con,
    "SELECT i.description, tag
     FROM files.images i
     CROSS JOIN LATERAL unnest(i.tags) AS tags(tag)
     WHERE i.file_hash = md5($1)",
    params = list(paste0(
      readBin(path, "raw", n = file.info(path)$size),
      collapse = ""
    ))
  )

  expect_identical(
    saved$description[[1]],
    "Image description with apostrophe's text"
  )
  expect_setequal(saved$tag, c("tag's", "tag,comma"))
})
