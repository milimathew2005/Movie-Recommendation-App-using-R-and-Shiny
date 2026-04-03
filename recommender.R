library(dplyr)
library(readr)
library(stringr)

# ─────────────────────────────────────────
# LOAD & CLEAN
# ─────────────────────────────────────────

movies <- read_csv("data/movies_metadata.csv",
                   show_col_types = FALSE, progress = FALSE)

movies$id           <- suppressWarnings(as.numeric(movies$id))
movies$vote_average <- suppressWarnings(as.numeric(movies$vote_average))
movies$vote_count   <- suppressWarnings(as.numeric(movies$vote_count))
movies$popularity   <- suppressWarnings(as.numeric(movies$popularity))
movies$runtime      <- suppressWarnings(as.numeric(movies$runtime))

movies <- movies %>%
  filter(!is.na(id), !is.na(title),
         !is.na(poster_path), poster_path != "",
         !is.na(vote_average), !is.na(popularity))

# ─────────────────────────────────────────
# EXTRACT GENRES
# ─────────────────────────────────────────

extract_genres <- function(g) {
  if (is.na(g) || g == "" || g == "[]") return(NA)
  tryCatch({
    m <- regmatches(g, gregexpr("(?<='name': ')[^']+", g, perl = TRUE))[[1]]
    if (length(m) == 0) NA else paste(m, collapse = "|")
  }, error = function(e) NA)
}

movies$genres <- sapply(movies$genres, extract_genres)
movies <- movies %>% filter(!is.na(genres)) %>% head(5000)

# Extract release year
movies$year <- as.integer(substr(movies$release_date, 1, 4))

# Clean overview
movies$overview <- ifelse(is.na(movies$overview),
                          "No description available.", movies$overview)

# ─────────────────────────────────────────
# FILTER POSTERS
# ─────────────────────────────────────────

movies$poster_file <- file.path("www/posters", sub("^/", "", movies$poster_path))

# Save full dataset for charts BEFORE filtering by poster availability
movies_all <- movies                                      # <-- NEW LINE

movies <- movies[file.exists(movies$poster_file), ]
movies$poster <- paste0("posters/", sub("^/", "", movies$poster_path))

cat(sprintf("[recommender] %d movies ready\n", nrow(movies)))

# ─────────────────────────────────────────
# GENRE LIST
# ─────────────────────────────────────────

get_genre_list <- function() {
  all_genres <- unlist(strsplit(movies$genres, "\\|"))
  counts <- sort(table(all_genres), decreasing = TRUE)

  preferred <- c("Action","Comedy","Drama","Thriller",
                 "Science Fiction","Horror","Romance","Adventure")

  available <- names(counts)

  result <- c(preferred[preferred %in% available],
              setdiff(available, preferred))

  head(result, 8)
}

# ─────────────────────────────────────────
# FEATURED MOVIE
# ─────────────────────────────────────────

get_featured_movie <- function() {
  movies %>%
    filter(vote_count >= 500, vote_average >= 7.5) %>%
    arrange(desc(popularity)) %>%
    slice(1)
}

# ─────────────────────────────────────────
# TRENDING
# ─────────────────────────────────────────

get_trending_movies <- function(n = 20) {
  movies %>%
    filter(vote_count >= 50) %>%
    arrange(desc(popularity)) %>%
    head(n)
}

# ─────────────────────────────────────────
# TOP RATED
# ─────────────────────────────────────────

get_top_rated <- function(n = 20) {
  trending_ids <- get_trending_movies(20)$id

  movies %>%
    filter(vote_count >= 200) %>%
    filter(!id %in% trending_ids) %>%
    arrange(desc(vote_average)) %>%
    head(n)
}

# ─────────────────────────────────────────
# BY GENRE
# ─────────────────────────────────────────

get_by_genre <- function(genre, n = 20, exclude_ids = c()) {
  movies %>%
    filter(str_detect(genres, fixed(genre))) %>%
    filter(!id %in% exclude_ids) %>%
    filter(vote_count >= 30) %>%
    arrange(desc(vote_average * log1p(vote_count))) %>%
    head(n)
}

# ─────────────────────────────────────────
# SEARCH
# ─────────────────────────────────────────

search_movies <- function(query) {
  if (is.null(query) || nchar(trimws(query)) < 1) return(data.frame())

  movies %>%
    filter(str_detect(tolower(title), tolower(trimws(query)))) %>%
    arrange(desc(popularity)) %>%
    head(12)
}

# ─────────────────────────────────────────
# REGRESSION MODEL (ML PART)
# ─────────────────────────────────────────

model_data <- movies %>%
  filter(!is.na(runtime), runtime > 30, runtime < 300,
         vote_count >= 10, !is.na(vote_average)) %>%
  mutate(
    log_votes = log1p(vote_count),
    log_pop   = log1p(popularity)
  )

rating_lm <- lm(vote_average ~ log_votes + log_pop + runtime,
                data = model_data)

# Add predicted rating to ALL movies
movies <- movies %>%
  mutate(
    log_votes = log1p(vote_count),
    log_pop   = log1p(popularity)
  )

movies$predicted_rating <- predict(rating_lm, newdata = movies)

# ─────────────────────────────────────────
# RECOMMEND (UPDATED WITH ML)
# ─────────────────────────────────────────

recommend_movies <- function(movie_title, n = 12) {

  idx <- which(movies$title == movie_title)
  if (length(idx) == 0) return(data.frame())

  src <- movies[idx[1], ]
  src_genres <- str_split(src$genres, "\\|")[[1]]

  # similarity function
  score_movie <- function(g) {
    cand_genres <- str_split(g, "\\|")[[1]]
    length(intersect(src_genres, cand_genres))
  }

  movies %>%
    filter(title != movie_title) %>%
    mutate(
      overlap = sapply(genres, score_movie),
      final_score = overlap * 2 + predicted_rating
    ) %>%
    filter(overlap >= 1, vote_count >= 30) %>%
    arrange(desc(final_score)) %>%
    head(n)
}