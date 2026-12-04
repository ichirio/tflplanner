# The tests send nothing to an AI and read no key: mock mode (R/ai_http.R),
# for this process and the app processes it starts.  A test of the real
# transport gives its own secret store and endpoint (test-ai-http.R).
local({
  old <- Sys.getenv("TFLPLANNER_AI_MOCK", unset = NA)
  Sys.setenv(TFLPLANNER_AI_MOCK = "true")
  withr::defer({
    if (is.na(old)) Sys.unsetenv("TFLPLANNER_AI_MOCK") else Sys.setenv(TFLPLANNER_AI_MOCK = old)
  }, envir = testthat::teardown_env())
})
