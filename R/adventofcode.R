adventofcode_load <- \() {
  suppressPackageStartupMessages({
    library(tidyverse)
    library(httr2)
    library(charcuterie)
    library(glue)
  })
}

adventofcode_input <- \(
  year = year(today()),
  day = day(today()),
  what = c("data.frame", "character"),
  text = NULL
) {
  if (!is.null(text)) {
    return(tibble(read.table(text = text)) |> setNames("x"))
  }

  session <- Sys.getenv("ADVENT_SESSION")
  if (session == "") {
    stop("Must set ADVENT_SESSION in .Renviron")
  }
  url <- paste0("https://adventofcode.com/", year, "/day/", day, "/input")
  tryCatch(
    {
      res <- request(url) |>
        req_cookies_set(session = session) |>
        req_perform()
    },
    error = \(e) stop("Error getting the input file")
  )
  text <- resp_body_string(res, encoding = "UTF-8")

  if (what[1] == "data.frame") {
    return(data.frame(x = text |> strsplit("\n") |> unlist()) |> as_tibble())
  }
  if (what[1] == "character") {
    return(text)
  }
}
