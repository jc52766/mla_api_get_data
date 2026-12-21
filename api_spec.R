

library(httr2)

spec_resp <- request("https://app.nlrsreports.mla.com.au/static/openapi.yaml") |>
  req_error(is_error = \(resp) FALSE) |>
  req_perform()

cat("status:", resp_status(spec_resp), "\n")
if (resp_status(spec_resp) == 200L) {
  writeLines(resp_body_string(spec_resp), "mla_openapi.yaml")
  cat("Saved mla_openapi.yaml\n")
}
