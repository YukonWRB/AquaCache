mock_dosnow_dopar <- function(obj, expr) {
  code <- substitute(expr)
  # Use doSNOW's export rules and simulate a worker without AquaCache as parent.
  worker_env <- new.env(parent = baseenv())
  worker_env$AquaConnect <- AquaCache::AquaConnect
  utils::getFromNamespace("getexports", "foreach")(
    code, worker_env, parent.frame()
  )
  results <- lapply(obj$iter, function(i) {
    worker_env$i <- i
    eval(code, envir = worker_env)
  })
  do.call(obj$combine, results)
}
