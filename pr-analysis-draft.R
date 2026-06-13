# Fetch and analyze pull request data from a GitHub repository.
#
# Requires:
#   install.packages(c("httr", "jsonlite", "dplyr", "lubridate"))
#
# Notes:
#   - Unauthenticated requests are limited to 60/hour. If you hit rate limits,
#     set a GitHub personal access token below to raise the limit to 5000/hour.

library(httr)
library(jsonlite)
library(dplyr)
library(lubridate)
library(ggplot2)

# ---------------------------------------------------------------------------
# Configuration
# ---------------------------------------------------------------------------
repo <- "pymc-devs/pymc"   # owner/repo
token <- NULL                # e.g. "ghp_xxx..." or NULL for unauthenticated

intervals <- list(
  "2016-11_to_2026-06" = c("2016-11-01", "2026-06-30")
)

# ---------------------------------------------------------------------------
# Fetching
# ---------------------------------------------------------------------------
fetch_prs <- function(repo, start_date, end_date) {
  all_items <- list()
  page <- 1

  repeat {
    url <- "https://api.github.com/search/issues"
    query <- list(
      q = paste0("repo:", repo, " type:pr created:", start_date, "..", end_date),
      per_page = 100,
      page = page
    )

    headers <- c(Accept = "application/vnd.github+json")
    if (!is.null(token)) {
      headers <- c(headers, Authorization = paste("Bearer", token))
    }

    resp <- GET(url, query = query, add_headers(.headers = headers))
    stop_for_status(resp)
    data <- fromJSON(content(resp, "text", encoding = "UTF-8"), flatten = TRUE)

    items <- data$items
    if (is.null(items) || nrow(items) == 0) break

    all_items[[length(all_items) + 1]] <- items[, c("number", "title", "created_at",
                                                      "closed_at", "state", "user.login")]

    if (nrow(items) < 100 || page >= 10) break

    page <- page + 1
    Sys.sleep(1)  # be polite re: rate limits
  }

  if (length(all_items) == 0) return(data.frame())
  bind_rows(all_items)
}

# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------
results <- list()

for (label in names(intervals)) {
  dates <- intervals[[label]]
  cat(sprintf("Fetching PRs for %s (%s to %s)...\n", label, dates[1], dates[2]))

  df <- fetch_prs(repo, dates[1], dates[2])
  df$created_at <- as_datetime(df$created_at)
  results[[label]] <- df

  cat(sprintf("  -> %d PRs opened\n", nrow(df)))

  # Save raw data to CSV
  filename <- paste0("prs_", label, ".csv")
  write.csv(df, filename, row.names = FALSE)
  cat(sprintf("  -> saved to %s\n", filename))

  # Quick monthly breakdown
  monthly <- df %>%
    mutate(month = floor_date(created_at, "month")) %>%
    count(month) %>%
    arrange(month)

  print(monthly)
  cat("\n")
}

# Summary
cat("Summary:\n")
for (label in names(results)) {
  cat(sprintf("  %s: %d PRs\n", label, nrow(results[[label]])))
}

d_month <- read.csv("prs_2016-11_to_2026-06.csv")

d_month %>%
    mutate(month = floor_date(created_at, "month")) %>%
    count(month) %>%
    arrange(month) |> 
  ggplot2::ggplot(aes(x = month, y = n))+
  geom_line() + 
  geom_point() +
  geom_hline(2022)