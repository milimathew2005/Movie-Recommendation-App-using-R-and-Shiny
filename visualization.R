library(shiny)
library(ggplot2)
library(dplyr)

# ── MODULE 4: ggplot2 chart functions ────────────────────────

cinescope_theme <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.background  = element_rect(fill = "#111111", color = NA),
      panel.background = element_rect(fill = "#111111", color = NA),
      panel.grid.major = element_line(color = "#1e1e1e"),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#cccccc"),
      axis.text        = element_text(color = "#888888"),
      axis.title       = element_text(color = "#aaaaaa"),
      plot.title       = element_text(color = "#ffffff", face = "bold", size = 14),
      plot.subtitle    = element_text(color = "#555555", size = 11),
      legend.position  = "none"
    )
}

# Bar chart — number of movies released per decade
plot_movies_by_decade <- function() {
  decade_df <- movies_all %>%
    filter(!is.na(year), year >= 1920, year <= 2020) %>%
    mutate(decade = paste0(floor(year / 10) * 10, "s")) %>%
    count(decade) %>%
    arrange(decade)

  ggplot(decade_df, aes(x = decade, y = n)) +
    geom_bar(stat = "identity", fill = "#e8001a", alpha = 0.85, width = 0.65) +
    geom_text(aes(label = n), vjust = -0.5, color = "#888888", size = 3.2) +
    labs(title    = "Movies by Decade",
         subtitle = "How many titles in the catalogue are from each era",
         x = NULL, y = "Number of Titles") +
    cinescope_theme()
}

# Horizontal bar chart — average audience rating per genre
plot_avg_rating_by_genre <- function() {
  genre_ratings <- movies_all %>%
    filter(!is.na(genres), vote_count >= 50) %>%
    tidyr::separate_rows(genres, sep = "\\|") %>%
    group_by(genres) %>%
    summarise(avg_rating = mean(vote_average, na.rm = TRUE),
              n          = n(), .groups = "drop") %>%
    filter(n >= 20) %>%
    arrange(desc(avg_rating)) %>%
    head(12)

  ggplot(genre_ratings,
         aes(x = reorder(genres, avg_rating), y = avg_rating)) +
    geom_bar(stat = "identity", fill = "#e8001a", alpha = 0.8, width = 0.65) +
    geom_text(aes(label = round(avg_rating, 2)),
              hjust = -0.2, color = "#888888", size = 3.2) +
    coord_flip(ylim = c(0, max(genre_ratings$avg_rating) * 1.1)) +
    labs(title    = "Avg Audience Rating by Genre",
         subtitle = "Genres with at least 20 well-voted titles",
         x = NULL, y = "Average Rating") +
    cinescope_theme()
}

# ── Movie card for horizontal rows ──────────────────────────
create_movie_card <- function(movie_id, title, poster, rating, year = "") {

  year_tag <- if (!is.na(year) && year != "" && year != "NA")
    tags$span(class = "card-year", year)
  else NULL

  div(
    class    = "movie-card",
    `data-id` = movie_id,
    onclick  = sprintf("Shiny.setInputValue('clicked_movie', '%s', {priority: 'event'})",
                       gsub("'", "\\\\'", movie_id)),

    div(class = "card-img-wrap",
      tags$img(src = poster, alt = title,
               onerror = "this.style.display='none';this.parentNode.classList.add('no-img')"),
      div(class = "card-overlay",
        div(class = "play-btn", HTML("&#9654;"))
      ),
      div(class = "card-rating",
        HTML(paste0("&#9733; ", round(rating, 1)))
      )
    ),

    div(class = "card-info",
      tags$p(class = "card-title", title),
      year_tag
    )
  )
}

# ── Section row (label + horizontal scroll) ─────────────────
create_section <- function(section_id, label, movies_df) {
  if (is.null(movies_df) || nrow(movies_df) == 0) return(NULL)

  cards <- lapply(seq_len(nrow(movies_df)), function(i) {
    create_movie_card(
      movie_id = as.character(movies_df$id[i]),
      title    = movies_df$title[i],
      poster   = movies_df$poster[i],
      rating   = movies_df$vote_average[i],
      year     = as.character(movies_df$year[i])
    )
  })

  div(class = "section",
    div(class = "section-header",
      tags$h2(label),
      div(class = "scroll-btns",
        tags$button(class = "scroll-btn", `data-target` = section_id,
                    `data-dir` = "left",  HTML("&#8249;")),
        tags$button(class = "scroll-btn", `data-target` = section_id,
                    `data-dir` = "right", HTML("&#8250;"))
      )
    ),
    div(class = "movie-row", id = section_id, cards)
  )
}