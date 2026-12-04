# A local stand-in for the Messages endpoints (Anthropic's /v1/messages,
# Bedrock's /model/<id>/invoke), for test-ai-http.R and the Bedrock check
# script.  Rscript ai-mock-server.R <port> <dir>
#   <dir>/req-<n>.json      each request as it came: method, path, query,
#                           headers, body (base64)
#   <dir>/reply-<n>.json    the n-th answer's body (the last one is reused);
#   <dir>/reply-<n>.status  its status (200 when there is none)
#   <dir>/reply-<n>.headers its headers besides Content-Type, "name: value" lines
# The server stops when <dir>/stop exists.
a <- commandArgs(TRUE)
port <- as.integer(a[1L])
dir <- a[2L]
n <- 0L
app <- list(call = function(req) {
  n <<- n + 1L
  body <- req$rook.input$read()
  h <- as.list(req$HEADERS)
  writeLines(jsonlite::toJSON(list(method = req$REQUEST_METHOD, path = req$PATH_INFO, query = req$QUERY_STRING,
                                   headers = h, body = jsonlite::base64_enc(body)),
                              auto_unbox = TRUE, null = "null"),
             file.path(dir, sprintf("req-%d.json", n)))
  replies <- sort(list.files(dir, "^reply-[0-9]+[.]json$"))
  k <- min(n, length(replies))
  f <- file.path(dir, sprintf("reply-%d.json", k))
  sf <- sub("[.]json$", ".status", f)
  hf <- sub("[.]json$", ".headers", f)
  hd <- list(`Content-Type` = "application/json")
  if (file.exists(hf)) {
    for (l in readLines(hf, warn = FALSE)) hd[[sub(":.*$", "", l)]] <- trimws(sub("^[^:]*:", "", l))
  }
  list(status = if (file.exists(sf)) as.integer(readLines(sf)) else 200L,
       headers = hd,
       body = paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
})
s <- httpuv::startServer("127.0.0.1", port, app)
writeLines("up", file.path(dir, "up"))
while (!file.exists(file.path(dir, "stop"))) httpuv::service(100)
httpuv::stopServer(s)
