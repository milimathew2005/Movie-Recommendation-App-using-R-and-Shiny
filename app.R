library(shiny)
library(dplyr)

source("recommender.R")
source("visualization.R")

# Pre-compute section data once at startup
genre_list    <- get_genre_list()
trending_data <- get_trending_movies(20)
toprated_data <- get_top_rated(20)
used_ids      <- c(trending_data$id, toprated_data$id)

genre_data <- lapply(genre_list, function(g) {
  get_by_genre(g, n = 20, exclude_ids = used_ids)
})
names(genre_data) <- genre_list

featured <- get_featured_movie()

# ─────────────────────────────────────────────────────────────
# UI
# ─────────────────────────────────────────────────────────────

ui <- fluidPage(
  title = "CineScope",

  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Bebas+Neue&family=Nunito:wght@300;400;600;700&display=swap"),

    tags$style(HTML("

/* ── Reset & base ── */
*, *::before, *::after { box-sizing: border-box; margin: 0; padding: 0; }

body {
  background: #080808;
  color: #e8e8e8;
  font-family: 'Nunito', sans-serif;
  font-weight: 400;
  overflow-x: hidden;
}

/* ── Navbar ── */
.navbar {
  position: fixed; top: 0; left: 0; right: 0; z-index: 1000;
  display: flex; align-items: center; justify-content: space-between;
  padding: 0 40px;
  height: 64px;
  background: linear-gradient(180deg, rgba(8,8,8,0.98) 0%, transparent 100%);
  border-bottom: 1px solid rgba(255,255,255,0.06);
  backdrop-filter: blur(8px);
}
.navbar-brand {
  font-family: 'Bebas Neue', cursive;
  font-size: 28px;
  letter-spacing: 3px;
  color: #e8001a;
  text-shadow: 0 0 30px rgba(232,0,26,0.5);
}
.navbar-search {
  display: flex; align-items: center;
  background: rgba(255,255,255,0.07);
  border: 1px solid rgba(255,255,255,0.12);
  border-radius: 8px;
  padding: 0 14px;
  gap: 10px;
  transition: all 0.2s;
  width: 280px;
}
.navbar-search:focus-within {
  border-color: rgba(232,0,26,0.6);
  background: rgba(255,255,255,0.1);
  box-shadow: 0 0 0 3px rgba(232,0,26,0.1);
}
.navbar-search svg { color: #888; flex-shrink: 0; }
.navbar-search input {
  background: none; border: none; outline: none;
  color: #e8e8e8; font-family: 'Nunito', sans-serif;
  font-size: 14px; width: 100%; padding: 10px 0;
}
.navbar-search input::placeholder { color: #555; }

/* ── Hero ── */
.hero {
  position: relative;
  height: 580px;
  margin-top: 64px;
  overflow: hidden;
}
.hero-bg {
  position: absolute; inset: 0;
  background-size: cover;
  background-position: center 20%;
  filter: brightness(0.35);


}

.hero-gradient {
  position: absolute; inset: 0;
  background: linear-gradient(
    90deg,  rgba(8,8,8,0.92) 0%, rgba(8,8,8,0.6) 40%, transparent 70%),
    linear-gradient(0deg, rgba(8,8,8,1) 0%, transparent 30%);
}
.hero-content {
  position: relative; z-index: 2;
  padding: 80px 60px;
  max-width: 560px;
  height: 100%;
  display: flex; flex-direction: column; justify-content: center; gap: 16px;
}
.hero-badge {
  display: inline-flex; align-items: center; gap: 8px;
  background: rgba(232,0,26,0.15);
  border: 1px solid rgba(232,0,26,0.4);
  color: #ff4d5e; font-size: 11px; font-weight: 700;
  letter-spacing: 2px; text-transform: uppercase;
  padding: 5px 12px; border-radius: 4px; width: fit-content;
}
.hero-title {
  font-family: 'Bebas Neue', cursive;
  font-size: clamp(36px, 5vw, 58px);
  line-height: 1.0;
  letter-spacing: 2px;
  color: #fff;
  text-shadow: 0 2px 20px rgba(0,0,0,0.8);
}
.hero-meta {
  display: flex; align-items: center; gap: 16px;
  font-size: 13px; color: #aaa; font-weight: 600;
}
.hero-meta .rating { color: #f5c518; }
.hero-overview {
  font-size: 14px; line-height: 1.7; color: #bbb;
  display: -webkit-box; -webkit-line-clamp: 3;
  -webkit-box-orient: vertical; overflow: hidden;
}
.hero-actions { display: flex; gap: 12px; margin-top: 8px; }
.btn-primary {
  background: #e8001a; color: #fff; border: none;
  padding: 12px 28px; border-radius: 8px;
  font-family: 'Nunito', sans-serif; font-size: 14px; font-weight: 700;
  cursor: pointer; transition: all 0.2s; letter-spacing: 0.5px;
  display: flex; align-items: center; gap: 8px;
}
.btn-primary:hover { background: #ff1a30; transform: translateY(-1px); box-shadow: 0 6px 20px rgba(232,0,26,0.4); }
.btn-secondary {
  background: rgba(255,255,255,0.1); color: #fff;
  border: 1px solid rgba(255,255,255,0.2);
  padding: 12px 28px; border-radius: 8px;
  font-family: 'Nunito', sans-serif; font-size: 14px; font-weight: 600;
  cursor: pointer; transition: all 0.2s;
  backdrop-filter: blur(4px);
}
.btn-secondary:hover { background: rgba(255,255,255,0.18); transform: translateY(-1px); }

/* ── Main content ── */
.content { padding: 0 40px 60px; }

/* ── Sections ── */
.section { margin-bottom: 48px; }
.section-header {
  display: flex; align-items: center; justify-content: space-between;
  margin-bottom: 16px;
}
.section-header h2 {
  font-family: 'Bebas Neue', cursive;
  font-size: 22px; letter-spacing: 2px; color: #f0f0f0;
  position: relative;
}
.section-header h2::before {
  content: ''; position: absolute; left: -14px; top: 50%;
  transform: translateY(-50%);
  width: 4px; height: 18px;
  background: #e8001a; border-radius: 2px;
}
.scroll-btns { display: flex; gap: 6px; }
.scroll-btn {
  width: 32px; height: 32px; border-radius: 50%;
  background: rgba(255,255,255,0.08);
  border: 1px solid rgba(255,255,255,0.15);
  color: #fff; font-size: 20px; line-height: 1;
  cursor: pointer; transition: all 0.2s;
  display: flex; align-items: center; justify-content: center;
}
.scroll-btn:hover { background: #e8001a; border-color: #e8001a; }

/* ── Movie row ── */
.movie-row {
  display: flex; gap: 14px;
  overflow-x: auto; overflow-y: visible;
  padding: 8px 4px 16px;
  scroll-behavior: smooth;
  -ms-overflow-style: none; scrollbar-width: none;
}
.movie-row::-webkit-scrollbar { display: none; }

/* ── Movie card ── */
.movie-card {
  flex-shrink: 0;
  width: 160px;
  cursor: pointer;
  transition: transform 0.25s ease;
}
.movie-card:hover { transform: scale(1.06); z-index: 10; }

.card-img-wrap {
  position: relative;
  width: 160px; height: 240px;
  border-radius: 10px; overflow: hidden;
  background: #1a1a1a;
}
.card-img-wrap img {
  width: 100%; height: 100%;
  object-fit: cover; display: block;
  transition: filter 0.25s;
}
.movie-card:hover .card-img-wrap img { filter: brightness(0.5); }

.card-overlay {
  position: absolute; inset: 0;
  display: flex; align-items: center; justify-content: center;
  opacity: 0; transition: opacity 0.25s;
}
.movie-card:hover .card-overlay { opacity: 1; }
.play-btn {
  width: 48px; height: 48px; border-radius: 50%;
  background: rgba(232,0,26,0.9);
  display: flex; align-items: center; justify-content: center;
  font-size: 18px; padding-left: 4px;
  box-shadow: 0 4px 20px rgba(232,0,26,0.5);
  transition: transform 0.2s;
}
.movie-card:hover .play-btn { transform: scale(1.1); }

.card-rating {
  position: absolute; top: 8px; right: 8px;
  background: rgba(0,0,0,0.75);
  backdrop-filter: blur(4px);
  color: #f5c518; font-size: 11px; font-weight: 700;
  padding: 3px 7px; border-radius: 5px;
  letter-spacing: 0.5px;
}

.card-info { padding: 8px 2px 0; }
.card-title {
  font-size: 12px; font-weight: 600; color: #ddd;
  white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
  margin: 0 0 3px;
}
.card-year { font-size: 11px; color: #666; font-weight: 400; }

/* ── Genre pills ── */
.genre-pills {
  display: flex; flex-wrap: wrap; gap: 8px;
  padding: 0 40px 32px;
}
.genre-pill {
  padding: 7px 18px; border-radius: 20px;
  background: rgba(255,255,255,0.07);
  border: 1px solid rgba(255,255,255,0.12);
  color: #bbb; font-size: 12px; font-weight: 700;
  letter-spacing: 0.5px; cursor: pointer;
  transition: all 0.2s; text-transform: uppercase;
}
.genre-pill:hover, .genre-pill.active {
  background: #e8001a; border-color: #e8001a;
  color: #fff; box-shadow: 0 4px 14px rgba(232,0,26,0.35);
}

/* ── Recommend bar ── */
.recommend-bar {
  display: flex; align-items: center; gap: 14px;
  padding: 20px 40px;
  background: rgba(255,255,255,0.03);
  border-top: 1px solid rgba(255,255,255,0.06);
  border-bottom: 1px solid rgba(255,255,255,0.06);
  margin-bottom: 16px;
}
.recommend-bar label {
  font-size: 13px; font-weight: 700; color: #888;
  letter-spacing: 1px; text-transform: uppercase;
  white-space: nowrap;
}
.recommend-bar select {
  flex: 1; max-width: 360px;
  background: rgba(255,255,255,0.07);
  border: 1px solid rgba(255,255,255,0.15);
  color: #e8e8e8; padding: 10px 14px;
  border-radius: 8px; font-family: 'Nunito', sans-serif;
  font-size: 13px; outline: none; cursor: pointer;
}
.recommend-bar select:focus { border-color: rgba(232,0,26,0.5); }
#recommend_btn {
  background: #e8001a; color: #fff; border: none;
  padding: 10px 24px; border-radius: 8px;
  font-family: 'Nunito', sans-serif; font-size: 13px; font-weight: 700;
  cursor: pointer; transition: all 0.2s; letter-spacing: 0.5px;
  white-space: nowrap;
}
#recommend_btn:hover { background: #ff1a30; box-shadow: 0 4px 16px rgba(232,0,26,0.4); }

/* ── Search results dropdown ── */
.search-dropdown {
  position: fixed; top: 64px; left: 0; right: 0; z-index: 1500;
  background: #111;
  border-bottom: 2px solid rgba(232,0,26,0.3);
  box-shadow: 0 12px 40px rgba(0,0,0,0.8);
  max-height: 420px; overflow-y: auto;
}
.search-dropdown-header {
  padding: 10px 40px 6px;
  font-size: 11px; font-weight: 700; letter-spacing: 2px;
  text-transform: uppercase; color: #555;
  border-bottom: 1px solid rgba(255,255,255,0.06);
}
.search-result-row {
  display: flex; align-items: center; gap: 16px;
  padding: 10px 40px; cursor: pointer;
  transition: background 0.15s;
  border-bottom: 1px solid rgba(255,255,255,0.04);
}
.search-result-row:hover { background: rgba(232,0,26,0.1); }
.search-result-row:hover .sr-title { color: #fff; }
.sr-poster {
  width: 36px; height: 54px; border-radius: 5px;
  object-fit: cover; flex-shrink: 0;
  background: #222;
}
.sr-info { flex: 1; min-width: 0; }
.sr-title {
  font-size: 14px; font-weight: 600; color: #ddd;
  white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
  margin-bottom: 3px; transition: color 0.15s;
}
.sr-meta { font-size: 11px; color: #666; display: flex; gap: 10px; }
.sr-rating { color: #f5c518; font-weight: 700; }
.sr-cta {
  font-size: 11px; color: #e8001a; font-weight: 700;
  letter-spacing: 0.5px; text-transform: uppercase;
  opacity: 0; transition: opacity 0.15s; white-space: nowrap;
}
.search-result-row:hover .sr-cta { opacity: 1; }

/* ── Modal ── */
.modal-backdrop-custom {
  position: fixed; inset: 0; z-index: 2000;
  background: rgba(0,0,0,0.85);
  backdrop-filter: blur(6px);
  display: flex; align-items: center; justify-content: center;
  animation: fadeIn 0.2s ease;
}
@keyframes fadeIn { from { opacity: 0; } to { opacity: 1; } }

.movie-modal {
  background: #141414;
  border: 1px solid rgba(255,255,255,0.1);
  border-radius: 16px;
  width: 760px; max-width: 95vw;
  max-height: 88vh; overflow-y: auto;
  position: relative;
  box-shadow: 0 24px 80px rgba(0,0,0,0.8);
  animation: slideUp 0.25s ease;
}
@keyframes slideUp { from { transform: translateY(30px); opacity: 0; } to { transform: translateY(0); opacity: 1; } }

.modal-close {
  position: absolute; top: 16px; right: 16px; z-index: 10;
  width: 36px; height: 36px; border-radius: 50%;
  background: rgba(255,255,255,0.1);
  border: 1px solid rgba(255,255,255,0.2);
  color: #fff; font-size: 18px; cursor: pointer;
  display: flex; align-items: center; justify-content: center;
  transition: background 0.2s;
}
.modal-close:hover { background: #e8001a; }
.modal-poster-banner {
  width: 100%; height: 300px; object-fit: cover;
  border-radius: 16px 16px 0 0;
  display: block;
}
.modal-banner-gradient {
  height: 80px; margin-top: -80px;
  background: linear-gradient(transparent, #141414);
  position: relative; z-index: 1;
}
.modal-body { padding: 0 32px 32px; position: relative; z-index: 2; }
.modal-title {
  font-family: 'Bebas Neue', cursive;
  font-size: 36px; letter-spacing: 2px; color: #fff;
  line-height: 1.1; margin-bottom: 12px;
}
.modal-chips {
  display: flex; flex-wrap: wrap; gap: 8px; margin-bottom: 16px;
}
.modal-chip {
  padding: 4px 12px; border-radius: 20px;
  background: rgba(232,0,26,0.15);
  border: 1px solid rgba(232,0,26,0.3);
  color: #ff6070; font-size: 11px; font-weight: 700;
  letter-spacing: 0.5px; text-transform: uppercase;
}
.modal-meta {
  display: flex; gap: 20px; margin-bottom: 16px;
  font-size: 13px; color: #888;
}
.modal-meta span { display: flex; align-items: center; gap: 5px; }
.modal-meta .highlight { color: #f5c518; font-weight: 700; }
.modal-overview {
  font-size: 14px; line-height: 1.8; color: #bbb;
}

/* ── Empty state ── */
.empty-state {
  text-align: center; padding: 60px 20px; color: #444;
}
.empty-state p { font-size: 16px; }

/* ── Explore charts ── */
.explore-charts {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 20px;
  margin-bottom: 48px;
}
.explore-chart-box {
  background: rgba(255,255,255,0.02);
  border: 1px solid rgba(255,255,255,0.07);
  border-radius: 12px;
  overflow: hidden;
}

/* ── Shiny overrides ── */
.container-fluid { padding: 0 !important; }
.shiny-html-output { display: contents; }

    ")),

    # Scroll button JS
    tags$script(HTML("
      document.addEventListener('click', function(e) {
        var btn = e.target.closest('.scroll-btn');
        if (!btn) return;
        var rowId = btn.getAttribute('data-target');
        var dir   = btn.getAttribute('data-dir');
        var row   = document.getElementById(rowId);
        if (row) row.scrollBy({ left: dir === 'right' ? 600 : -600, behavior: 'smooth' });
      });



    "))
  ),

  # ── Navbar ──
  div(class = "navbar",
    div(class = "navbar-brand", "CINESCOPE"),
    div(class = "navbar-search",
      tags$svg(xmlns="http://www.w3.org/2000/svg", width="14", height="14",
               viewBox="0 0 24 24", fill="none", stroke="currentColor",
               `stroke-width`="2.5",
        tags$circle(cx="11", cy="11", r="8"),
        tags$line(x1="21", y1="21", x2="16.65", y2="16.65")
      ),
      tags$input(id = "search_query", type = "text",
                 placeholder = "Search movies...",
                 oninput = "Shiny.setInputValue('search_query', this.value, {priority:'event'})")
    )
  ),

  # ── Search results ──
  uiOutput("search_results_ui"),

  # ── Hero banner ──
  if (nrow(featured) > 0) {
    div(class = "hero",
      div(class = "hero-bg", id = "hero-bg",
          style = paste0("background-image: url('", featured$poster[1], "')")),
      div(class = "hero-gradient"),
      div(class = "hero-content",
        div(class = "hero-badge", "🔥 Featured Today"),
        div(class = "hero-title", featured$title[1]),
        div(class = "hero-meta",
          span(class = "rating",
               paste("★", round(featured$vote_average[1], 1))),
          span(ifelse(!is.na(featured$year[1]), featured$year[1], "")),
          span(ifelse(!is.na(featured$runtime[1]),
                      paste(featured$runtime[1], "min"), ""))
        ),
        div(class = "hero-overview",
            substr(featured$overview[1], 1, 220)),
        div(class = "hero-actions",
          tags$button(class = "btn-primary",
            onclick = sprintf("Shiny.setInputValue('clicked_movie','%s',{priority:'event'})",
                              as.character(featured$id[1])),
            HTML("&#9654;  More Info")
          ),
          tags$button(class = "btn-secondary",
            onclick = sprintf("document.getElementById('selected_movie').value='%s'; Shiny.setInputValue('selected_movie','%s'); document.getElementById('recommend_btn').click();",
                              gsub("'","\\\\'", featured$title[1]),
                              gsub("'","\\\\'", featured$title[1])),
            "Similar Movies"
          )
        )
      )
    )
  },

  # ── Genre filter pills ──
  div(class = "genre-pills",
    lapply(genre_list, function(g) {
      tags$button(class = "genre-pill",
                  onclick = sprintf("Shiny.setInputValue('genre_filter','%s',{priority:'event'})", g),
                  g)
    })
  ),

  # ── Recommend bar ──
  div(class = "recommend-bar",
    tags$label(`for` = "selected_movie", "Find Similar →"),
    tags$select(id = "selected_movie",
      lapply(movies$title, function(t) tags$option(value = t, t))
    ),
    tags$button(id = "recommend_btn",
                onclick = "Shiny.setInputValue('recommend_clicked', Math.random(), {priority:'event'})",
                "Get Recommendations")
  ),

  # ── Dynamic content ──
  div(class = "content",
    uiOutput("search_rec_ui"),
    uiOutput("recommendations_ui"),
    uiOutput("genre_filter_ui"),

    # ── Explore Charts (Module 4: ggplot) ──
    div(class = "section",
      div(class = "section-header", tags$h2("📈 Explore the Catalogue")),
      div(class = "explore-charts",
        div(class = "explore-chart-box",
            plotOutput("plot_decades", height = "280px")),
        div(class = "explore-chart-box",
            plotOutput("plot_genre_ratings", height = "280px"))
      )
    ),

    create_section("trending", "🔥 Trending Now",    trending_data),
    create_section("toprated", "⭐ Top Rated",        toprated_data),
    lapply(genre_list, function(g) {
      create_section(paste0("genre_", gsub(" ", "_", g)),
                     paste("🎬", g),
                     genre_data[[g]])
    })
  ),

  # ── Movie detail modal ──
  uiOutput("movie_modal_ui")
)

# ─────────────────────────────────────────────────────────────
# SERVER
# ─────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  # Build lookup table: id -> movie row
  movie_lookup <- setNames(
    lapply(seq_len(nrow(movies)), function(i) movies[i, ]),
    as.character(movies$id)
  )

  # ── Search dropdown ──
  output$search_results_ui <- renderUI({
    q <- input$search_query
    if (is.null(q) || nchar(trimws(q)) < 2) return(NULL)

    results <- search_movies(q)
    if (nrow(results) == 0) return(NULL)

    div(class = "search-dropdown",
      div(class = "search-dropdown-header",
          paste(nrow(results), "results — click to see recommendations")),
      lapply(seq_len(nrow(results)), function(i) {
        mid   <- as.character(results$id[i])
        mtitle <- results$title[i]
        div(class = "search-result-row",
          onclick = sprintf(
            "Shiny.setInputValue('search_selected', '%s', {priority:'event'});
             var inp = document.getElementById('search_query');
             if(inp){ inp.value=''; }
             Shiny.setInputValue('search_query', '', {priority:'event'});",
            gsub("'", "\\\\'", mtitle)
          ),
          tags$img(class = "sr-poster", src = results$poster[i], alt = mtitle),
          div(class = "sr-info",
            div(class = "sr-title", mtitle),
            div(class = "sr-meta",
              span(class = "sr-rating",
                   paste("★", round(results$vote_average[i], 1))),
              span(ifelse(!is.na(results$year[i]), as.character(results$year[i]), ""))
            )
          ),
          span(class = "sr-cta", "See Recommendations →")
        )
      })
    )
  })

  # ── Recommendations from search ──
  output$search_rec_ui <- renderUI({
    title <- input$search_selected
    if (is.null(title) || title == "") return(NULL)

    recs <- recommend_movies(title)
    if (is.null(recs) || nrow(recs) == 0) {
      return(div(class = "empty-state",
                 tags$p(paste("No similar movies found for:", title))))
    }
    tagList(
      div(style = "padding: 0 40px 8px;",
        div(style = "display:flex; align-items:center; gap:12px; margin-bottom:4px;",
          div(style = "width:4px;height:22px;background:#e8001a;border-radius:2px;"),
          div(style = "font-family:'Bebas Neue',cursive;font-size:14px;letter-spacing:2px;color:#888;",
              "BECAUSE YOU SEARCHED"),
          div(style = "font-family:'Bebas Neue',cursive;font-size:22px;letter-spacing:2px;color:#f0f0f0;",
              toupper(title))
        )
      ),
      create_section("search_recs", paste("🔍 Similar to:", title), recs)
    )
  })

  # ── Genre filter ──
  output$genre_filter_ui <- renderUI({
    g <- input$genre_filter
    if (is.null(g)) return(NULL)

    filtered <- get_by_genre(g, n = 20)
    create_section(
      paste0("filter_", gsub(" ", "_", g)),
      paste("🎯 Filtered:", g),
      filtered
    )
  })

  # ── Recommendations (from dropdown bar) ──
  output$recommendations_ui <- renderUI({
    req(input$recommend_clicked)

    movie_title <- input$selected_movie
    recs <- recommend_movies(movie_title)

    if (is.null(recs) || nrow(recs) == 0) {
      return(div(class = "empty-state",
                 tags$p("No recommendations found. Try another movie.")))
    }

    create_section("recs", paste("💡 Because you liked:", movie_title), recs)
  })

  # ── Explore charts (Module 4: ggplot) ──
  output$plot_decades      <- renderPlot({ plot_movies_by_decade()    }, bg = "#111111")
  output$plot_genre_ratings <- renderPlot({ plot_avg_rating_by_genre() }, bg = "#111111")

  # ── Movie detail modal ──
  output$movie_modal_ui <- renderUI({
    mid <- input$clicked_movie
    if (is.null(mid) || mid == "") return(NULL)

    m <- movie_lookup[[as.character(mid)]]
    if (is.null(m)) return(NULL)

    genre_chips <- if (!is.na(m$genres)) {
      lapply(strsplit(m$genres, "\\|")[[1]], function(g)
        span(class = "modal-chip", g))
    } else NULL

    runtime_txt <- if (!is.na(m$runtime) && m$runtime > 0)
      paste(m$runtime, "min") else "N/A"
    year_txt <- if (!is.na(m$year)) m$year else ""

    div(class = "modal-backdrop-custom",
        onclick = "if(event.target===this) Shiny.setInputValue('clicked_movie','',{priority:'event'})",

      div(class = "movie-modal",
        tags$button(class = "modal-close",
                    onclick = "Shiny.setInputValue('clicked_movie','',{priority:'event'})",
                    HTML("&times;")),

        tags$img(class = "modal-poster-banner",
                 src = m$poster, alt = m$title),
        div(class = "modal-banner-gradient"),

        div(class = "modal-body",
          div(class = "modal-title", m$title),
          div(class = "modal-chips", genre_chips),
          div(class = "modal-meta",
            tags$span(class = "highlight",
                      paste("★", round(m$vote_average, 1))),
            tags$span(paste("📅", year_txt)),
            tags$span(paste("⏱", runtime_txt)),
            tags$span(paste("🗳", format(m$vote_count, big.mark=","), "votes"))
          ),
          div(class = "modal-overview", m$overview),
          div(style = "margin-top: 24px;",
            tags$button(class = "btn-primary",
              onclick = sprintf(
                "Shiny.setInputValue('clicked_movie','',{priority:'event'});
                 document.getElementById('selected_movie').value='%s';
                 Shiny.setInputValue('selected_movie','%s');
                 document.getElementById('recommend_btn').click();",
                gsub("'", "\\\\'", m$title),
                gsub("'", "\\\\'", m$title)
              ),
              "Find Similar Movies"
            )
          )
        )
      )
    )
  })
}

shinyApp(ui, server)