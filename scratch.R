rm(list = ls())

library(dplyr)
library(tidyverse)
library(strucchange)
library(lubridate)
library(plm)
library(lmtest)
library(sandwich)
library(ggrepel)
library(glmnet)

GAMES <- c("mtg")
KEY <- c("set", "source", "card_id", "finish")

df <- read.csv("prices.csv") %>%
  filter(source %in% GAMES) %>%
  mutate(date = as.Date(date)) %>%
  mutate(source = as.factor(source)) %>%
  mutate(set = as.factor(set)) %>%
  mutate(finish = as.factor(finish))

daily_interest_df <- read.csv("interests.csv") %>%
  mutate(Time = as.Date(Time))

weekly_interest_df <- read.csv("weekly_interest.csv") %>%
  mutate(Time = as.Date(Time))

twitch_df <- read.csv("Twitch_game_data.csv") %>%
  filter(Game == "Magic: The Gathering") %>%
  mutate(
    date = as.Date(sprintf("%04d-%02d-01", Year, Month))
  )

sets <- read.csv("sets.csv")%>%
  select(code, releaseDate, totalSetSize) %>%
  mutate(releaseDate = as.Date(releaseDate), code = as.factor(tolower(code)))

release_dates <- sets %>%
  filter(code %in% df$set) %>%
  filter(min(df$date) <= releaseDate, releaseDate <= max(df$date))

bans <- as.Date(c(
  "October 12, 2026",
  "September 22, 2026",
  "August 10, 2026",
  "June 29, 2026",
  "May 18, 2026",
  "March 23, 2026",
  "February 9, 2026",
  "January 20, 2026",
  "November 10, 2025",
  "August 19, 2025",
  "August 1, 2025",
  "June 30, 2025",
  "October 20, 2025",
  "April 22, 2025",
  "March 31, 2025",
  "February 11, 2024",
  "December 16, 2024",
  "November 12, 2024",
  "October 22, 2024",
  "September 23, 2024",
  "August 26, 2024",
  "June 24, 2024",
  "June 6, 2024",
  "June 3, 2024",
  "May 13, 2024",
  "April 8, 2024",
  "March 11, 2024"
), format = "%B %d, %Y")

write.csv(bans, "bans.csv")


rev <- read.csv("MTGquarterlyRev.csv") %>%
  mutate(Date = as.Date(Date, format = "%m/%d/%Y"))

tournaments <- read.csv("MagicTournaments.csv")

ggplot(rev, aes(x = Date, y = Net.Revenue)) +
  geom_line() +
  labs(
    x = NULL,
    y = "Net Revenue",
 ) +
  theme_minimal()

ggplot(twitch_df, aes(x = date, y = Avg_viewers)) +
  geom_line() +
  labs(
    x = NULL,
    y = "Avg viewers",
  ) +
  theme_minimal()

ggplot(daily_interest_df, aes(x = Time, y = Magic..The.Gathering)) +
  geom_line() +
  labs(
    x = NULL,
    y = "MTG interest",
  ) +
  theme_minimal()




unheartbeat <- function(df, 
                        start_date = min(df$date),
                        end_date = max(df$date), 
                        step_size = "weeks",
                        carry_in = TRUE) {
  grid <- seq(as.Date(start_date), as.Date(end_date), by = step_size)
  
  if (!carry_in) {
    df <- df |> filter(date >= min(grid))
  }
  
  df |> 
    complete(date = grid) |> 
    arrange(date, .by_group = TRUE) |>
    fill(price)
}

end_date   <- max(df$date)
week_start <- floor_date(min(df$date), "week", week_start = 4)

weeks <- tibble(week = seq(week_start,
                           floor_date(end_date, "week", week_start = 4),
                           by = "week")) |>
  mutate(week_end = pmin(week + 6, end_date))

df_weekly <- df |>
  distinct(across(all_of(KEY))) |>
  cross_join(weeks) |>
  left_join(
    df |> select(all_of(KEY), obs_date = date, price),
    by = join_by(set, source, card_id, finish, closest(week_end >= obs_date)),
    multiple = "last"
  ) |>
  select(-obs_date, -week_end) |>
  rename(date = week) |>
  group_by(across(all_of(KEY)))

MIN_OBS <- 52

series_len <- df_weekly %>%
  filter(!is.na(price)) %>%
  count(across(all_of(KEY)), name = "n_obs")

keep <- series_len |>
  ungroup() |>
  filter(n_obs >= MIN_OBS) |>
  select(all_of(KEY))

df_weekly_f <- df_weekly |>
  ungroup() |>
  semi_join(keep, by = KEY) |>
  group_by(card_id, set, source, finish)

write.csv(df_weekly_f, "weekly_price.csv")

summary(df_weekly_f)
boxplot(df_weekly_f$price)

high_price_len <- df_weekly_f %>%
  filter(price >= 550) %>%
  filter(!is.na(price)) %>%
  count(across(all_of(KEY)), name = "n_obs")

df_set_mean_price <- df_weekly_f %>%
  ungroup() %>%
  filter(!is.na(price)) %>%
  group_by(set, source, finish, date) %>%
  summarise(
    mean_price   = mean(price),
    median_price = median(price),
    n_cards      = n(),
    .groups = "drop"
  )

df_mean_price <- df_weekly_f %>%
  ungroup() %>%
  filter(!is.na(price)) %>%
  group_by(source, finish, date) %>%
  summarise(
    mean_price   = mean(price),
    median_price = median(price),
    log_mean_price = mean(log(price)),
    log_diff_mean_price = mean(diff(log(price))),
    n_cards      = n(),
    .groups = "drop"
  )

ggplot(df_mean_price, aes(x = date, y = n_cards, colour = finish)) +
  geom_line() +
  labs(
    x = NULL,
    y = "num cards",
  ) +
  theme_minimal()

ggplot(df_mean_price, aes(x = date, y = mean_price, colour = finish)) +
  geom_line() +
  labs(
    x = NULL,
    y = "mean price",
  ) +
  theme_minimal()

ggplot(df_mean_price, aes(x = date, y = log_mean_price, colour = finish)) +
  geom_line() +
  labs(
    x = NULL,
    y = "log mean price",
  ) +
  theme_minimal()

ggplot(df_mean_price, aes(x = date, y = log_diff_mean_price, colour = finish)) +
  geom_line() +
  labs(
    x = NULL,
    y = "log diff price",
  ) +
  theme_minimal()

series <- ts(df_mean_price$log_diff_mean_price)

breakpoints(series ~ 1)

# df_weekly_lp_f <- df_weekly_f %>%
#  filter(price <= 550)

###### find breakpoints 

library(dplyr)
library(tidyr)
library(tibble)
library(strucchange)
library(parallel)

.detect_series <- function(dat, max_breaks = NULL) {
  
  dat <- dat[!is.na(dat$price) & !is.na(dat$date), , drop = FALSE]
  dat <- dat[order(dat$date), , drop = FALSE]
  
  empty <- tibble::tibble(index = integer(), date = dat$date[0], price = numeric())
  
  if (nrow(dat) < 3) {
    return(list(result = empty, skipped = TRUE))
  }
  
  price_ts <- stats::ts(dat$price)
  
  bp <- tryCatch(
    {
      if (is.null(max_breaks)) {
        strucchange::breakpoints(price_ts ~ 1)
      } else {
        strucchange::breakpoints(price_ts ~ 1, breaks = max_breaks)
      }
    },
    error = function(e) NULL
  )
  
  indices <- if (is.null(bp)) integer() else bp$breakpoints
  indices <- indices[!is.na(indices)]
  
  if (length(indices) == 0) {
    return(list(result = empty, skipped = FALSE))
  }
  
  list(
    result = tibble::tibble(
      index = indices,
      date  = dat$date[indices],
      price = dat$price[indices]
    ),
    skipped = FALSE
  )
}

find_breakpoints <- function(df,
                             max_breaks = NULL,
                             workers    = max(1L, parallel::detectCores() - 1L),
                             progress   = TRUE) {
  
  series_keys <- c("card_id", "set", "source", "finish")
  
  nested <- df %>%
    ungroup() %>%
    select(all_of(c(series_keys, "date", "price"))) %>%
    nest(data = c(date, price), .by = all_of(series_keys))
  
  n_series_total <- nrow(nested)
  
  if (workers > 1) {
    cl <- parallel::makeCluster(workers)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterExport(cl, ".detect_series")
    
    run_chunk <- function(x) {
      parallel::parLapplyLB(cl, x, .detect_series, max_breaks = max_breaks, chunk.size = 1)
    }
    chunk_size <- workers * 4
  } else {
    run_chunk  <- function(x) lapply(x, .detect_series, max_breaks = max_breaks)
    chunk_size <- 10
  }
  
  idx_chunks <- split(seq_len(n_series_total),
                      ceiling(seq_len(n_series_total) / chunk_size))
  results <- vector("list", n_series_total)
  
  if (progress) pb <- txtProgressBar(min = 0, max = max(n_series_total, 1), style = 3)
  
  for (idx in idx_chunks) {
    results[idx] <- run_chunk(nested$data[idx])
    if (progress) setTxtProgressBar(pb, max(idx))
  }
  
  if (progress) close(pb)
  
  n_skipped <- sum(vapply(results, function(r) r$skipped, logical(1)))
  if (n_skipped > 0) {
    message(n_skipped, " of ", n_series_total,
            " series skipped (fewer than 3 non-missing observations).")
  }
  
  breakpoints_df <- nested %>%
    select(-data) %>%
    mutate(bp = lapply(results, function(r) r$result)) %>%
    unnest(bp)
  
  freq_table <- breakpoints_df %>%
    count(date, name = "n_series") %>%
    mutate(pct_of_series = round(100 * n_series / n_series_total, 1)) %>%
    arrange(desc(n_series), date)
  
  attr(freq_table, "by_series") <- breakpoints_df
  
  freq_table
}

bps <- find_breakpoints(df_weekly_f)

write.csv(bps, "breakpoints.csv")

bps <- read.csv("breakpoints.csv") %>%
  mutate(date = as.Date(date))

ggplot(bps, aes(x = date, y = pct_of_series)) +
  geom_col(fill = "steelblue") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b %Y") +
  labs(x = NULL, y = "% of series with a breakpoint",
       title = "Breakpoints by date") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 2) Top 15 dates, horizontal bars with labels
bps %>%
  slice_max(n_series, n = 15, with_ties = FALSE) %>%
  ggplot(aes(x = pct_of_series, y = reorder(format(date), pct_of_series))) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = paste0(pct_of_series, "%")), hjust = -0.1, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = "% of series with a breakpoint", y = NULL,
       title = "Top 15 breakpoint dates") +
  theme_minimal()
  

##### panel regress on SOS

library(fixest)

lotr_event_date <- as.Date("2023-06-23")   # LOTR: Tales of Middle-earth release
sos_event_date <- as.Date("2026-04-24")   # Secrets of Strixhaven release

df_sos <- df_weekly_f %>%
  mutate(
    rel_week = as.integer(round(as.numeric(date - sos_event_date) / 7))
  ) %>%
  filter(rel_week >= -12, rel_week <= 12)   # ±12 weeks

m <- feols(log(price) ~  i(rel_week, ref=-1) | source^set^finish^card_id,
           data = df_sos,
           cluster = ~set)
summary(m)


##### diffed interests

df_interest <- read.csv("5yearInterest.csv") %>%
  mutate(Time = as.Date(Time))

df_web_interest <- read.csv("5yearWebInterest.csv") %>%
  mutate(Time = as.Date(Time))

library(dplyr)
library(tidyr)
library(ggplot2)

summary(df_interest)
youtube_interest <- df_interest |>
  setNames(c("date", "Magic: The Gathering", "Pok\u00e9mon TCG",
             "Yu-Gi-Oh! TCG", "Collectible card game")) |>
  mutate(date = as.Date(date)) |>
  pivot_longer(-date, names_to = "game", values_to = "interest")

web_interest <- df_web_interest |>
  setNames(c("date", "Magic: The Gathering", "Pok\u00e9mon TCG",
             "Yu-Gi-Oh! TCG", "Collectible card game")) |>
  mutate(date = as.Date(date)) |>
  pivot_longer(-date, names_to = "game", values_to = "interest")

youtube_events <- tribble(
  ~date,        ~game,                   ~description,
  "2022-01-01", "Yu-Gi-Oh! TCG",         "Master Duel release",
  "2023-01-01", "Pok\u00e9mon TCG",      "Crown Zenith",
  "2023-02-01", "Magic: The Gathering",  "ONE release",
  "2023-04-01", "Magic: The Gathering",  "MOM release",
  "2023-07-01", "Magic: The Gathering",  "LOTR release",
  "2024-06-01", "Magic: The Gathering",  "MH3 release",
  "2024-10-01", "Pok\u00e9mon TCG",      "Pocket TCG release",
  "2024-10-01", "Collectible card game", "Pocket TCG release",
  "2022-12-01", "Collectible card game", "One Piece EN launch",
  "2023-03-01", "Collectible card game", "One Piece OP-02",
  "2023-04-01", "Yu-Gi-Oh! TCG", "25th Anniversary Edition",
  "2025-07-01", "Yu-Gi-Oh! TCG", "Return of Starlight Rares",
  "2026-08-01", "Pok\u00e9mon TCG", "30th Celebration release",
  "2026-04-01", "Yu-Gi-Oh! TCG", "Rarity Collection 5",
  "2026-07-01", "Yu-Gi-Oh! TCG", "Chaos origins",
) |>
  mutate(date = as.Date(date)) |>
  left_join(youtube_interest, by = c("date", "game"))

web_events <- tribble(
  ~date,        ~game,                   ~description,
  "2022-01-01", "Yu-Gi-Oh! TCG",         "Master Duel release",
  "2023-01-01", "Pok\u00e9mon TCG",      "Crown Zenith",
  "2023-02-01", "Magic: The Gathering",  "ONE release",
  "2023-04-01", "Magic: The Gathering",  "MOM release",
  "2023-07-01", "Magic: The Gathering",  "LOTR release",
  "2024-06-01", "Magic: The Gathering",  "MH3 release",
  "2024-10-01", "Pok\u00e9mon TCG",      "Pocket TCG release",
  "2024-10-01", "Collectible card game", "Pocket TCG release",
  "2022-12-01", "Collectible card game", "One Piece EN launch",
  "2023-03-01", "Collectible card game", "One Piece OP-02",
  "2023-04-01", "Yu-Gi-Oh! TCG", "25th Anniversary Edition",
  "2025-07-01", "Yu-Gi-Oh! TCG", "Return of Starlight Rares",
  "2026-08-01", "Pok\u00e9mon TCG", "30th Celebration release",
  "2026-04-01", "Yu-Gi-Oh! TCG", "Rarity Collection 5",
  "2026-07-01", "Yu-Gi-Oh! TCG", "Chaos origins",
  "2025-09-01", "Pok\u00e9mon TCG", "Mega evolutions return",
  "2025-06-01", "Magic: The Gathering", "Final Fantasy release",
  "2025-09-01", "Magic: The Gathering", "Marvel's Spider-Man release",
  "2026-01-01", "Magic: The Gathering", "Lorwyn eclipsed",
  "2026-08-01", "Magic: The Gathering", "the hobbit",
) |>
  mutate(date = as.Date(date)) |>
  left_join(web_interest, by = c("date", "game"))

p <- ggplot(youtube_interest, aes(date, interest, colour = game)) +
  geom_line() +
  geom_segment(data = youtube_events, aes(xend = date, yend = 0), linetype = "dotted") +
  geom_point(data = youtube_events, size = 3) +
  geom_text_repel(data = youtube_events, aes(label = description),
                  nudge_y = 10, show.legend = FALSE) +
  labs(x = NULL, y = "Youtube Interest index", colour = NULL) +
  theme_minimal() +
  theme(legend.position = "top")
p

p <- ggplot(web_interest, aes(date, interest, colour = game)) +
  geom_line() +
  geom_segment(data = web_events, aes(xend = date, yend = 0), linetype = "dotted") +
  geom_point(data = web_events, size = 3) +
  geom_text_repel(data = web_events, aes(label = description),
                  nudge_y = 10, show.legend = FALSE) +
  labs(x = NULL, y = "Web Interest index", colour = NULL) +
  theme_minimal() +
  theme(legend.position = "top")
p



##### interest regressions

long_interest <- read.csv("monthly_mtg_web_interest.csv") %>%
  mutate(date = as.Date(Time)) %>%
  mutate(interest = Magic..The.Gathering) %>%
  arrange(date) %>% 
  mutate(t = row_number())

mtg_releases <- tribble(
  ~release_date, ~set,                              ~type,
  # 2004
  "2004-02-06", "Darksteel",                        "Expansion",
  "2004-06-04", "Fifth Dawn",                       "Expansion",
  "2004-10-01", "Champions of Kamigawa",            "Expansion",
  "2004-11-20", "Unhinged",                         "Un-set",
  # 2005
  "2005-02-04", "Betrayers of Kamigawa",            "Expansion",
  "2005-06-03", "Saviors of Kamigawa",              "Expansion",
  "2005-07-29", "Ninth Edition",                    "Core Set",
  "2005-10-07", "Ravnica: City of Guilds",          "Expansion",
  # 2006
  "2006-02-03", "Guildpact",                        "Expansion",
  "2006-05-05", "Dissension",                       "Expansion",
  "2006-07-21", "Coldsnap",                         "Expansion",
  "2006-10-06", "Time Spiral",                      "Expansion",
  # 2007
  "2007-02-02", "Planar Chaos",                     "Expansion",
  "2007-05-04", "Future Sight",                     "Expansion",
  "2007-07-13", "Tenth Edition",                    "Core Set",
  "2007-10-12", "Lorwyn",                           "Expansion",
  # 2008
  "2008-02-01", "Morningtide",                      "Expansion",
  "2008-05-02", "Shadowmoor",                       "Expansion",
  "2008-07-25", "Eventide",                         "Expansion",
  "2008-10-03", "Shards of Alara",                  "Expansion",
  # 2009
  "2009-02-06", "Conflux",                          "Expansion",
  "2009-04-30", "Alara Reborn",                     "Expansion",
  "2009-07-17", "Magic 2010",                       "Core Set",
  "2009-10-02", "Zendikar",                         "Expansion",
  # 2010
  "2010-02-05", "Worldwake",                        "Expansion",
  "2010-04-23", "Rise of the Eldrazi",              "Expansion",
  "2010-07-16", "Magic 2011",                       "Core Set",
  "2010-10-01", "Scars of Mirrodin",                "Expansion",
  # 2011
  "2011-02-04", "Mirrodin Besieged",                "Expansion",
  "2011-05-13", "New Phyrexia",                     "Expansion",
  "2011-07-15", "Magic 2012",                       "Core Set",
  "2011-09-30", "Innistrad",                        "Expansion",
  # 2012
  "2012-02-03", "Dark Ascension",                   "Expansion",
  "2012-05-04", "Avacyn Restored",                  "Expansion",
  "2012-07-13", "Magic 2013",                       "Core Set",
  "2012-10-05", "Return to Ravnica",                "Expansion",
  # 2013
  "2013-02-01", "Gatecrash",                        "Expansion",
  "2013-05-03", "Dragon's Maze",                    "Expansion",
  "2013-07-19", "Magic 2014",                       "Core Set",
  "2013-09-27", "Theros",                           "Expansion",
  # 2014
  "2014-02-07", "Born of the Gods",                 "Expansion",
  "2014-05-02", "Journey into Nyx",                 "Expansion",
  "2014-07-18", "Magic 2015",                       "Core Set",
  "2014-09-26", "Khans of Tarkir",                  "Expansion",
  # 2015
  "2015-01-23", "Fate Reforged",                    "Expansion",
  "2015-03-27", "Dragons of Tarkir",                "Expansion",
  "2015-07-17", "Magic Origins",                    "Core Set",
  "2015-10-02", "Battle for Zendikar",              "Expansion",
  # 2016
  "2016-01-22", "Oath of the Gatewatch",            "Expansion",
  "2016-04-08", "Shadows over Innistrad",           "Expansion",
  "2016-07-22", "Eldritch Moon",                    "Expansion",
  "2016-09-30", "Kaladesh",                         "Expansion",
  # 2017
  "2017-01-20", "Aether Revolt",                    "Expansion",
  "2017-04-28", "Amonkhet",                         "Expansion",
  "2017-07-14", "Hour of Devastation",              "Expansion",
  "2017-09-29", "Ixalan",                           "Expansion",
  "2017-12-08", "Unstable",                         "Un-set",
  # 2018
  "2018-01-19", "Rivals of Ixalan",                 "Expansion",
  "2018-04-27", "Dominaria",                        "Expansion",
  "2018-07-13", "Core Set 2019",                    "Core Set",
  "2018-10-05", "Guilds of Ravnica",                "Expansion",
  # 2019
  "2019-01-25", "Ravnica Allegiance",               "Expansion",
  "2019-05-03", "War of the Spark",                 "Expansion",
  "2019-06-14", "Modern Horizons",                  "Supplemental",
  "2019-07-12", "Core Set 2020",                    "Core Set",
  "2019-10-04", "Throne of Eldraine",               "Expansion",
  # 2020
  "2020-01-24", "Theros Beyond Death",              "Expansion",
  "2020-02-28", "Unsanctioned",                     "Un-set",
  "2020-04-17", "Ikoria: Lair of Behemoths",        "Expansion",
  "2020-07-03", "Core Set 2021",                    "Core Set",
  "2020-09-25", "Zendikar Rising",                  "Expansion",
  # 2021
  "2021-02-05", "Kaldheim",                         "Expansion",
  "2021-04-23", "Strixhaven: School of Mages",      "Expansion",
  "2021-06-18", "Modern Horizons 2",                "Supplemental",
  "2021-07-23", "Adventures in the Forgotten Realms", "Expansion",
  "2021-09-24", "Innistrad: Midnight Hunt",         "Expansion",
  "2021-11-19", "Innistrad: Crimson Vow",           "Expansion",
  # 2022
  "2022-02-18", "Kamigawa: Neon Dynasty",           "Expansion",
  "2022-04-29", "Streets of New Capenna",           "Expansion",
  "2022-09-09", "Dominaria United",                 "Expansion",
  "2022-10-07", "Unfinity",                         "Un-set",
  "2022-10-07", "Warhammer 40,000 Commander",       "Universes Beyond",
  "2022-11-18", "The Brothers' War",                "Expansion",
  # 2023
  "2023-02-10", "Phyrexia: All Will Be One",        "Expansion",
  "2023-04-21", "March of the Machine",             "Expansion",
  "2023-06-23", "The Lord of the Rings: Tales of Middle-earth", "Universes Beyond",
  "2023-09-08", "Wilds of Eldraine",                "Expansion",
  "2023-10-13", "Doctor Who",                       "Universes Beyond",
  "2023-11-17", "The Lost Caverns of Ixalan",       "Expansion",
  # 2024
  "2024-02-09", "Murders at Karlov Manor",          "Expansion",
  "2024-03-08", "Fallout",                          "Universes Beyond",
  "2024-04-19", "Outlaws of Thunder Junction",      "Expansion",
  "2024-06-14", "Modern Horizons 3",                "Supplemental",
  "2024-07-05", "Assassin's Creed",                 "Universes Beyond",
  "2024-08-02", "Bloomburrow",                      "Expansion",
  "2024-09-27", "Duskmourn: House of Horror",       "Expansion",
  "2024-11-15", "Foundations",                      "Core Set",
  # 2025
  "2025-02-14", "Aetherdrift",                      "Expansion",
  "2025-04-11", "Tarkir: Dragonstorm",              "Expansion",
  "2025-06-13", "Final Fantasy",                    "Universes Beyond",
  "2025-08-01", "Edge of Eternities",               "Expansion",
  "2025-09-26", "Marvel's Spider-Man",              "Universes Beyond",
  "2025-11-21", "Avatar: The Last Airbender",       "Universes Beyond",
  # 2026
  "2026-01-23", "Lorwyn Eclipsed",                  "Expansion",
  "2026-03-06", "Teenage Mutant Ninja Turtles",     "Universes Beyond",
  "2026-04-24", "Secrets of Strixhaven",            "Expansion",
  "2026-06-26", "Marvel Super Heroes",              "Universes Beyond",
  "2026-08-14", "The Hobbit",                       "Universes Beyond",
  "2026-10-02", "Reality Fracture",                 "Expansion",
  "2026-11-13", "Star Trek",                        "Universes Beyond"
) |>
  mutate(
    release_date = as.Date(release_date),
    year = as.integer(format(release_date, "%Y")),
    .after = release_date
  ) |>
  arrange(release_date)

mtg_releases


df <- long_interest %>%
  mutate(
    log_interest = log(interest),
    log_t = log(t)
  )

model <- lm(log_interest ~ log_t, data = df)
summary(model)

# dummy matrix: one column per release
D <- sapply(mtg_releases$release_date, function(d) as.integer(df$Time >= d))
colnames(D) <- make.names(paste0("dum_", mtg_releases$set))

# trend-break interaction matrix
I <- sweep(D, 1, df$log_id, `*`)
colnames(I) <- make.names(paste0("int_", mtg_releases$set))

# combine design matrix
X <- cbind(log_id = df$log_id, D, I)
y <- df$log_interest

# Fit OLS
fit <- lm.fit(x = cbind(1, X), y = df$log_interest)
summary(fit)

# Lasso fit
set.seed(123)
cvfit <- cv.glmnet(
  x = X,
  y = y,
  alpha = 1.0,
  standardize = TRUE
)

plot(cvfit)
coef(cvfit, s = "lambda.min")

beta <- coef(cvfit, s = "lambda.1se")
selected <- rownames(beta)[as.vector(beta != 0)]
selected <- setdiff(selected, "(Intercept)")
selected

X_df <- as.data.frame(X)

refit_df <- cbind(y = y, X_df[, selected, drop = FALSE])

form <- as.formula(
  paste("y ~", paste(selected, collapse = " + "))
)

refit <- lm(form, data = refit_df)
summary(refit)
car::vif(refit)

#


###### grouped regressions

# H_0: log(y) ~ alpha + beta*log(t)


model <- lm(log_interest ~ log_t, data = df)
summary(model)

df

library(dplyr)
library(purrr)
library(lubridate)

create_intervention_variables <- function(trends, releases) {
  
  intervention_types <- unique(releases$type)
  
  trends <- trends %>%
    arrange(date) %>%
    mutate(t = row_number())
  
  releases <- releases %>%
    mutate(release_month = floor_date(release_date, "month")) %>%
    left_join(
      trends %>% select(date, t),
      by = c("release_month" = "date")
    )
  
  intervention_data <- map_dfc(intervention_types, function(g) {
    
    release_times <- releases$t[releases$type == g]
    
    tibble(
      !!paste0("N_", g) := map_int(trends$t, \(i) {
        sum(release_times <= i)
      }),
      
      !!paste0("L_", g) := map_dbl(trends$t, \(i) {
        sum(log(i / release_times[release_times <= i]))
      })
    )
  })
  
  bind_cols(trends, intervention_data)
}

mtg_releases<-mtg_releases%>%
  mutate(type = make.names(type, unique = FALSE))

df <- create_intervention_variables(df, mtg_releases)

# Identify intervention types
intervention_types <- unique(mtg_releases$type)

# Construct formula
intervention_terms <- unlist(
  lapply(intervention_types, \(g) {
    c(paste0("N_", g), paste0("L_", g))
  })
)

model_formula <- reformulate(
  c("log(t)", intervention_terms),
  response = "log(interest)"
)

# Estimate model
mtg_model <- lm(
  model_formula,
  data = df
)

summary(mtg_model)

mtg_hac <- coeftest(
  mtg_model,
  vcov. = NeweyWest(
    mtg_model,
    lag = 12,
    prewhite = FALSE,
    adjust = TRUE
  )
)
mtg_hac

#vif colliniarity
library(car)
car::vif(mtg_model)

# correlation matrix
df %>%
  select(log_t = t, starts_with("N_"), starts_with("L_")) %>%
  mutate(log_t = log(log_t)) %>%
  cor() %>%
  round(2)


X <- model.matrix(mtg_model)[, -1]

kappa(scale(X))

##### alternative specifications
df <- df %>%
  mutate(
    N_total = N_Expansion + N_Un.set + N_Core.Set +
      N_Supplemental + N_Universes.Beyond,
    
    L_total = L_Expansion + L_Un.set + L_Core.Set +
      L_Supplemental + L_Universes.Beyond,
    
    N_Standard = N_Expansion + N_Core.Set,
    
    L_Standard = L_Expansion + L_Core.Set
  )

model_A <- lm(
  log(interest) ~ log(t) + N_total + L_total,
  data = df
)

summary(model_A)

car::vif(model_A)

model_B <- lm(
  log(interest) ~ log(t) +
    N_Expansion + N_Un.set + N_Core.Set +
    N_Supplemental + N_Universes.Beyond +
    L_total,
  data = df
)

summary(model_B)
car::vif(model_B)

model_C <- lm(
  log(interest) ~ log(t) +
    N_Standard + N_Supplemental + N_Universes.Beyond +
    L_Standard + L_Supplemental + L_Universes.Beyond,
  data = df
)

summary(model_C)
car::vif(model_C)

model_D <- lm(
  log(interest) ~ log(t) +
    L_Standard,
  data = df
)

summary(model_D)
car::vif(model_D)


models <- list(
  A = model_A,
  B = model_B,
  C = model_C,
  D = model_D
)

hac_results <- lapply(models, \(m) {
  coeftest(
    m,
    vcov. = NeweyWest(
      m,
      lag = 12,
      prewhite = FALSE,
      adjust = TRUE
    )
  )
})

hac_results
