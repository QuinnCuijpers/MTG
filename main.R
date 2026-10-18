rm(list = ls())

library(dplyr)
library(tidyverse)
library(strucchange)
library(lubridate)

GAMES <- c("mtg")
KEY <- c("set", "source", "card_id", "finish")

df <- read.csv("prices.csv") %>%
  filter(source %in% GAMES) %>%
  mutate(date = as.Date(date)) %>%
  mutate(source = as.factor(source)) %>%
  mutate(set = as.factor(set))

interest_df <- read.csv("interests.csv") %>%
  mutate(Time = as.Date(Time))

twitch_df <- read.csv("Twitch_game_data.csv") %>%
  filter(Game == "Magic: The Gathering")

unheartbeat <- function(df, 
                        start_date = min(df$date),
                        end_date = max(df$date), 
                        step_size = "weeks",
                        carry_in = TRUE) {
  grid <- seq(as.Date(start_date), as.Date(end_date), by = step_size)
  
  if (!carry_in) {
    df |> filter(date >= min(grid))
  }
  
  df |> 
    complete(date = grid) |> 
    arrange(date, .by_group = TRUE) |>
    fill(price)
}

plot_breakpoints <- function(df, max_breaks = NULL) {
  
  # Process each independent price series
  results <- df %>%
    group_by(card_id, set, source, finish) %>%
    group_modify(~ {
      dat <- .x %>%
        arrange(date) %>%
        filter(!is.na(price), !is.na(date))
      
      if (nrow(dat) < 3) {
        message("Skipping series with too few observations.")
        return(tibble())
      }
      
      # Detect breakpoints
      price_ts <- ts(dat$price)
      
      bp <- if (is.null(max_breaks)) {
        breakpoints(price_ts ~ 1)
      } else {
        breakpoints(price_ts ~ 1, breaks = max_breaks)
      }
      
      # Remove NA breakpoint indices
      indices <- bp$breakpoints
      indices <- indices[!is.na(indices)]
      
      # Map indices to dates
      dates <- dat$date[indices]
      
      # Plot price series
      p <- ggplot(dat, aes(x = date, y = price)) +
        geom_line() +
        geom_vline(
          xintercept = as.numeric(dates),
          linetype = "dashed",
          color = "red",
          linewidth = 0.6
        ) +
        labs(
          x = NULL,
          y = "Price",
          title = paste(
            "Card:", .y$card_id,
            "| Set:", .y$set,
            "| Source:", .y$source,
            " | Finish:", .y$finish
          ),
          subtitle = paste(length(dates), "breakpoint(s) detected")
        ) +
        theme_minimal()
      
      print(p)
      
      # Print breakpoint dates
      if (length(dates) > 0) {
        cat(
          "\nBreakpoints for card_id =", .y$card_id,
          "| set =", .y$set,
          "| source =", .y$source, "\n"
        )
        
        print(data.frame(
          Index = indices,
          Date = dates,
          Price = dat$price[indices]
        ), row.names = FALSE)
      } else {
        cat(
          "\nNo breakpoints detected for card_id =", .y$card_id,
          "| set =", .y$set,
          "| source =", .y$source, "\n"
        )
      }
      
      # Return results for this series
      tibble(
        index = indices,
        date = dates,
        price = dat$price[indices]
      )
    }) %>%
    ungroup()
  
  invisible(results)
}

end_date <- as.Date(max(df$date))
start_date_daily <- end_date - 90

grouped_df <- df |>
  group_by(set, source, card_id, finish) |>
  unheartbeat(min(as.Date(df$date)), start_date_daily, "weeks") |>
  unheartbeat(start_date = start_date_daily, end_date = end_date, "days") 

df_weekly <- grouped_df %>%
  mutate(week = floor_date(date, "week", week_start = 4)) %>%  # Thursday-based;
  group_by(week, .add = TRUE) %>%
  slice_max(date, n = 1, with_ties = FALSE) %>%   # last observation in each week
  ungroup() %>%
  arrange(week)

  df_weekly <- df_weekly %>%
    mutate(date = as.POSIXct(week)) %>%
  select(-week) %>%
  group_by(card_id, set, source, finish)

plot_breakpoints(df_weekly)

series_len <- df_weekly %>%
  filter(!is.na(price)) %>%
  count(across(all_of(KEY)), name = "n_obs")

min(series_len$n_obs)

series_len %>% arrange(n_obs) %>% head(50)

summary(series_len$n_obs)
quantile(series_len$n_obs, c(.01, .05, .1, .25, .5))

df %>%
  filter(set == "sum", card_id == "161") %>%
  group_by(finish) %>%
  summarise(n_obs = n(), first = min(date), last = max(date),
            min_price = min(price), max_price = max(price))
df %>%
  group_by(set) %>%
  summarise(first = min(date), last = max(date), n_cards = n_distinct(card_id)) %>%
  arrange(desc(first))


MIN_SEG <- 8

# share of series long enough to test, by set
df_weekly %>%
  filter(!is.na(price)) %>%
  count(across(all_of(KEY)), name = "n_obs") %>%
  group_by(set) %>%
  summarise(series = n(),
            testable = sum(n_obs >= 2 * MIN_SEG),
            median_obs = median(n_obs),
            .groups = "drop") %>%
  mutate(share = testable / series) %>%
  arrange(share)

# when did each SUM card first appear?
df %>%
  filter(set == "sum") %>%
  group_by(card_id) %>%
  summarise(first = min(date)) %>%
  count(first) %>%
  arrange(desc(first))

len <- df_weekly %>%
  filter(!is.na(price)) %>%
  count(across(all_of(KEY)), name = "n_obs")

len %>% count(testable = n_obs >= 2 * MIN_SEG)
mean(len$n_obs >= 2 * MIN_SEG)
quantile(len$n_obs, c(.05, .25, .5, .75))

len <- ungroup(len)
sapply(c(8, 12, 16), function(m) mean(len$n_obs >= 2 * m))
