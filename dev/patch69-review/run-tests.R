readRenviron(path.expand("~/.Renviron"))
test_server <- Sys.getenv("aquacacheTestHost")
stopifnot(nzchar(test_server), nzchar(Sys.getenv("aquacacheHostProd")), test_server != Sys.getenv("aquacacheHostProd"))
Sys.setenv(aquacacheName = "testdb", aquacacheHost = test_server)
results <- testthat::test_local(".", filter = "import-mapping|missing-import|discrete-import-results|direct-import",
  reporter = "summary", stop_on_failure = TRUE)
report <- as.data.frame(results)
stopifnot(all(report$failed == 0L), !any(report$error))
