# BBC News and DEFRA Plymouth air quality analysis
#
# This script reconstructs the coursework workflow described in the PDF report.
# It loads the BBC News CSV, prepares the DEFRA Plymouth air quality files,
# and creates tidy outputs for topic analysis, sentiment analysis, Zipf's law,
# and sliding-window pollutant correlations.

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(tidytext)
  library(zoo)
})

options(readr.show_col_types = FALSE)

project_dir <- getwd()
bbc_path <- file.path(project_dir, "bbc_news_20220307_20240703.csv")
defra_zip_path <- file.path(project_dir, "data_polution.zip")
defra_dir <- file.path(project_dir, "data_polution")

if (!file.exists(bbc_path)) {
  stop("BBC CSV not found: ", bbc_path)
}

if (!dir.exists(defra_dir)) {
  if (!file.exists(defra_zip_path)) {
    stop("DEFRA data folder not found and ZIP archive is missing: ", defra_zip_path)
  }
  unzip(defra_zip_path, exdir = project_dir)
}

safe_mean <- function(x) {
  if (all(is.na(x))) {
    NA_real_
  } else {
    mean(x, na.rm = TRUE)
  }
}

clean_guid <- function(guid) {
  str_remove(guid, "#\\d+$")
}

extract_url_path <- function(guid_clean) {
  str_extract(guid_clean, "(?<=bbc\\.co\\.uk/|bbc\\.com/).*")
}

extract_section <- function(url_path) {
  str_extract(url_path, "^[^/]+")
}

extract_subsection <- function(url_path) {
  str_extract(url_path, "^[^/]+/[^/]+")
}

classify_topic <- function(section, subsection, title_lower, description_lower) {
  text_blob <- str_c(title_lower, description_lower, sep = " ")

  case_when(
    section == "sport" ~ "Sport",
    section == "business" ~ "Business",
    section == "politics" ~ "Politics",
    section == "technology" ~ "Technology",
    section == "science" ~ "Science",
    section == "education" ~ "Education",
    section == "health" ~ "Health",
    section == "entertainment" ~ "Entertainment",
    section == "world" | str_detect(subsection, "^news/world|^world") ~ "International",
    str_detect(text_blob, "\b(crime|murder|attack|police|court|trial|incident|shooting|stabbing|arrest)\b") ~ "Crime & Incident",
    str_detect(text_blob, "\b(sport|football|cricket|tennis|rugby|golf|premier league|champions league|olympic)\b") ~ "Sport",
    str_detect(text_blob, "\b(business|market|company|finance|economy|bank|shares|profit|inflation)\b") ~ "Business",
    str_detect(text_blob, "\b(politic|election|government|parliament|minister|mp\b|policy)\b") ~ "Politics",
    str_detect(text_blob, "\b(health|nhs|hospital|doctor|cancer|covid|vaccine|medical)\b") ~ "Health",
    str_detect(text_blob, "\b(technology|tech|software|ai|app|internet|computer|cyber)\b") ~ "Technology",
    str_detect(text_blob, "\b(science|space|research|climate|environment)\b") ~ "Science",
    str_detect(text_blob, "\b(education|school|university|student|exam|teacher)\b") ~ "Education",
    str_detect(text_blob, "\b(entertainment|film|music|tv|television|celebrity|theatre)\b") ~ "Entertainment",
    TRUE ~ "Other"
  )
}

classify_region <- function(subsection) {
  case_when(
    str_starts(subsection, "uk-") ~ "UK",
    subsection %in% c("uk", "live/uk", "live/uk-scotland", "live/uk-politics") ~ "UK",
    subsection %in% c("world-europe", "world-europe-jersey", "live/world-europe") ~ "Europe",
    subsection %in% c("world-us-canada", "live/world-us-canada") ~ "US/Canada",
    subsection == "world-africa" ~ "Africa",
    subsection %in% c("world-middle-east", "live/world-middle-east") ~ "Middle East",
    subsection %in% c("world-asia", "world-asia-china", "world-asia-india", "world-asia-pacific", "world-south-asia") ~ "Asia",
    subsection == "world-latin-america" ~ "Latin America",
    subsection == "world-australia" ~ "Australia",
    TRUE ~ "Other/Unknown"
  )
}

load_bbc_news <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    mutate(
      pub_datetime = parse_date_time(pubDate, orders = c("a, d b Y H:M:S", "a, d b Y H:M:S z"), tz = "GMT"),
      pub_date = as.Date(pub_datetime),
      pub_year = year(pub_datetime),
      pub_month = floor_date(pub_datetime, unit = "month"),
      day_of_week = wday(pub_datetime, label = TRUE, abbr = FALSE),
      hour_of_day = hour(pub_datetime),
      guid_clean = clean_guid(guid),
      title_lower = str_to_lower(title),
      description_lower = str_to_lower(description)
    ) %>%
    filter(
      pub_datetime >= ymd_hms("2022-03-01 00:00:00", tz = "GMT"),
      pub_datetime < ymd_hms("2024-07-01 00:00:00", tz = "GMT")
    )
}

prepare_bbc_news <- function(df) {
  df %>%
    mutate(
      url_path = extract_url_path(guid_clean),
      section = extract_section(url_path),
      subsection = extract_subsection(url_path),
      section_group = case_when(
        section %in% c("news", "sport") ~ section,
        TRUE ~ "other"
      ),
      topic = classify_topic(section, subsection, title_lower, description_lower),
      region = classify_region(subsection)
    ) %>%
    distinct(guid_clean, title_lower, description_lower, .keep_all = TRUE)
}

bbc_news_raw <- load_bbc_news(bbc_path)
bbc_duplicates <- bbc_news_raw %>%
  group_by(guid_clean) %>%
  filter(n() > 1) %>%
  arrange(guid_clean, pub_datetime)

bbc_duplicate_summary <- bbc_duplicates %>%
  summarise(
    versions = n(),
    n_titles = n_distinct(title_lower),
    n_descs = n_distinct(description_lower),
    .groups = "drop"
  )

bbc_exact_duplicates <- bbc_news_raw %>%
  group_by(title_lower, guid_clean, description_lower) %>%
  filter(n() > 1) %>%
  arrange(guid_clean)

bbc_news <- prepare_bbc_news(bbc_news_raw)

bbc_monthly_publications <- bbc_news %>%
  count(pub_month, name = "n_articles")

bbc_weekday_publications <- bbc_news %>%
  count(day_of_week, name = "n_articles") %>%
  mutate(day_of_week = factor(day_of_week, levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")))

bbc_hourly_publications <- bbc_news %>%
  count(hour_of_day, name = "n_articles")

bbc_topic_counts <- bbc_news %>%
  count(topic, sort = TRUE, name = "n_articles")

bbc_region_counts <- bbc_news %>%
  count(region, sort = TRUE, name = "n_articles")

bbc_region_topic_counts <- bbc_news %>%
  count(region, topic, name = "n_articles")

bbc_topic_trends <- bbc_news %>%
  mutate(pub_month = floor_date(pub_datetime, "month")) %>%
  count(pub_month, topic, name = "n_articles")

bbc_length_summary <- bbc_news %>%
  mutate(
    title_chars = nchar(title),
    description_chars = nchar(description)
  ) %>%
  group_by(topic) %>%
  summarise(
    n_articles = n(),
    mean_title_chars = mean(title_chars),
    median_title_chars = median(title_chars),
    mean_desc_chars = mean(description_chars),
    median_desc_chars = median(description_chars),
    .groups = "drop"
  )

bbc_text <- bbc_news %>%
  mutate(article_text = str_c(title, description, sep = " "))

bbc_word_freq_overall <- bbc_text %>%
  select(article_text) %>%
  unnest_tokens(word, article_text) %>%
  count(word, sort = TRUE, name = "frequency") %>%
  mutate(
    rank = row_number(),
    log_rank = log10(rank),
    log_freq = log10(frequency)
  )

bbc_word_freq_by_topic <- bbc_text %>%
  select(topic, article_text) %>%
  unnest_tokens(word, article_text) %>%
  count(topic, word, sort = TRUE, name = "frequency") %>%
  group_by(topic) %>%
  mutate(
    rank = row_number(),
    log_rank = log10(rank),
    log_freq = log10(frequency)
  ) %>%
  ungroup()

bbc_zipf_overall_lm <- lm(log_freq ~ log_rank, data = bbc_word_freq_overall)
bbc_zipf_by_topic_lm <- bbc_word_freq_by_topic %>%
  group_by(topic) %>%
  group_map(~ lm(log_freq ~ log_rank, data = .x), .keep = TRUE)

nrc_sentiments <- get_sentiments("nrc")

bbc_sentiment_tokens <- bbc_news %>%
  mutate(article_id = row_number(), article_text = str_c(title, description, sep = " ")) %>%
  select(article_id, pub_month, topic, title, description, article_text) %>%
  unnest_tokens(word, article_text) %>%
  inner_join(nrc_sentiments, by = "word", relationship = "many-to-many")

bbc_sentiment_distribution <- bbc_sentiment_tokens %>%
  count(sentiment, sort = TRUE, name = "word_count")

bbc_monthly_net_sentiment <- bbc_sentiment_tokens %>%
  count(pub_month, sentiment, name = "word_count") %>%
  pivot_wider(names_from = sentiment, values_from = word_count, values_fill = 0) %>%
  mutate(net_sentiment = positive - negative) %>%
  arrange(pub_month)

bbc_sentiment_by_topic <- bbc_sentiment_tokens %>%
  count(topic, sentiment, name = "word_count") %>%
  pivot_wider(names_from = sentiment, values_from = word_count, values_fill = 0) %>%
  mutate(net_sentiment = positive - negative) %>%
  arrange(desc(net_sentiment))

bbc_title_sentiment <- bbc_news %>%
  mutate(article_id = row_number()) %>%
  select(article_id, title) %>%
  unnest_tokens(word, title) %>%
  inner_join(nrc_sentiments, by = "word", relationship = "many-to-many") %>%
  count(sentiment, name = "word_count")

bbc_description_sentiment <- bbc_news %>%
  mutate(article_id = row_number()) %>%
  select(article_id, description) %>%
  unnest_tokens(word, description) %>%
  inner_join(nrc_sentiments, by = "word", relationship = "many-to-many") %>%
  count(sentiment, name = "word_count")

read_defra_site_year <- function(site, year) {
  file_path <- file.path(defra_dir, sprintf("%s_%d.csv", site, year))
  if (!file.exists(file_path)) {
    stop("Missing DEFRA file: ", file_path)
  }

  measurement_names <- c(
    "date", "time",
    "pm10_conc", "pm10_status", "pm10_unit",
    "no_conc", "no_status", "no_unit",
    "no2_conc", "no2_status", "no2_unit",
    "nox_conc", "nox_status", "nox_unit",
    "pm10_nonvolatile_conc", "pm10_nonvolatile_status", "pm10_nonvolatile_unit",
    "pm25_nonvolatile_conc", "pm25_nonvolatile_status", "pm25_nonvolatile_unit",
    "o3_conc", "o3_status", "o3_unit",
    "pm25_conc", "pm25_status", "pm25_unit",
    "pm10_volatile_conc", "pm10_volatile_status", "pm10_volatile_unit",
    "pm25_volatile_conc", "pm25_volatile_status", "pm25_volatile_unit"
  )

  defra_data <- read_csv(file_path, skip = 4, show_col_types = FALSE, na = c("", "NA"), name_repair = "minimal")
  names(defra_data) <- measurement_names[seq_len(ncol(defra_data))]

  defra_data %>%
    filter(str_trim(date) != "", str_trim(time) != "") %>%
    mutate(
      site = site,
      year = year,
      datetime = suppressWarnings(dmy_hm(str_c(date, time, sep = " "), tz = "GMT"))
    ) %>%
    mutate(
      across(
        any_of(c(
          "pm10_conc", "no_conc", "no2_conc", "nox_conc",
          "pm10_nonvolatile_conc", "pm25_nonvolatile_conc", "o3_conc",
          "pm25_conc", "pm10_volatile_conc", "pm25_volatile_conc"
        )),
        as.numeric
      )
    ) %>%
    filter(!is.na(datetime)) %>%
    select(datetime, site, year, any_of(c("pm10_conc", "no_conc", "no2_conc", "nox_conc", "pm25_conc", "o3_conc")))
}

load_defra_data <- function() {
  sites <- c("PLYM", "PLYR")
  years <- 2020:2025

  crossing(site = sites, year = years) %>%
    mutate(data = map2(site, year, read_defra_site_year)) %>%
    select(data) %>%
    unnest(data)
}

defra_all <- load_defra_data()

defra_monthly_means <- defra_all %>%
  mutate(month = floor_date(datetime, "month")) %>%
  group_by(site, month) %>%
  summarise(
    across(c(pm10_conc, no_conc, no2_conc, nox_conc, pm25_conc, o3_conc), safe_mean),
    .groups = "drop"
  )

defra_daily_no2 <- defra_all %>%
  filter(site == "PLYM") %>%
  mutate(date = as.Date(datetime)) %>%
  group_by(date) %>%
  summarise(no2_conc = safe_mean(no2_conc), .groups = "drop")

defra_hourly_profile <- defra_all %>%
  filter(site == "PLYM") %>%
  mutate(hour = hour(datetime)) %>%
  group_by(hour) %>%
  summarise(
    no2_conc = safe_mean(no2_conc),
    no_conc = safe_mean(no_conc),
    nox_conc = safe_mean(nox_conc),
    pm10_conc = safe_mean(pm10_conc),
    o3_conc = safe_mean(o3_conc),
    .groups = "drop"
  )

defra_daily_pollutants <- defra_all %>%
  filter(site == "PLYM") %>%
  mutate(date = as.Date(datetime)) %>%
  group_by(date) %>%
  summarise(
    across(c(no_conc, no2_conc, nox_conc, pm10_conc, o3_conc), safe_mean),
    .groups = "drop"
  ) %>%
  arrange(date)

rolling_correlations <- function(df, pollutants, window_size = 30) {
  df <- df %>% arrange(date)
  pair_list <- combn(pollutants, 2, simplify = FALSE)

  map_dfr(pair_list, function(pair) {
    x <- df[[pair[[1]]]]
    y <- df[[pair[[2]]]]

    correlation_values <- rollapplyr(
      seq_len(nrow(df)),
      width = window_size,
      fill = NA_real_,
      partial = FALSE,
      FUN = function(index_window) {
        cor(x[index_window], y[index_window], use = "complete.obs")
      }
    )

    tibble(
      date = df$date,
      pair = str_c(pair[[1]], " - ", pair[[2]]),
      correlation = correlation_values
    )
  })
}

defra_sliding_window_correlations <- rolling_correlations(
  defra_daily_pollutants,
  pollutants = c("no_conc", "no2_conc", "nox_conc", "pm10_conc", "o3_conc"),
  window_size = 30
)

analysis_results <- list(
  bbc_news = bbc_news,
  bbc_duplicates = bbc_duplicates,
  bbc_duplicate_summary = bbc_duplicate_summary,
  bbc_exact_duplicates = bbc_exact_duplicates,
  bbc_monthly_publications = bbc_monthly_publications,
  bbc_weekday_publications = bbc_weekday_publications,
  bbc_hourly_publications = bbc_hourly_publications,
  bbc_topic_counts = bbc_topic_counts,
  bbc_region_counts = bbc_region_counts,
  bbc_region_topic_counts = bbc_region_topic_counts,
  bbc_topic_trends = bbc_topic_trends,
  bbc_length_summary = bbc_length_summary,
  bbc_word_freq_overall = bbc_word_freq_overall,
  bbc_word_freq_by_topic = bbc_word_freq_by_topic,
  bbc_zipf_overall_lm = bbc_zipf_overall_lm,
  bbc_sentiment_distribution = bbc_sentiment_distribution,
  bbc_monthly_net_sentiment = bbc_monthly_net_sentiment,
  bbc_sentiment_by_topic = bbc_sentiment_by_topic,
  bbc_title_sentiment = bbc_title_sentiment,
  bbc_description_sentiment = bbc_description_sentiment,
  defra_all = defra_all,
  defra_monthly_means = defra_monthly_means,
  defra_daily_no2 = defra_daily_no2,
  defra_hourly_profile = defra_hourly_profile,
  defra_sliding_window_correlations = defra_sliding_window_correlations
)

message("Analysis complete. Objects are available in `analysis_results`.")
