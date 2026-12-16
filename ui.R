# ===========================================================================
# NEON Small Mammal Tracker — ui.R
# A dark "night-field observatory" dashboard for chasing individual rodents
# across the National Ecological Observatory Network.
# ===========================================================================

# `spin()` and `info_pop()` now live in global.R so server.R can use them too.

# a card header with the title on the left and an info popover pushed right
card_head <- function(icon, title, ..., scope = NULL)
  bslib::card_header(class = "with-info", bsicons::bs_icon(icon),
                     tags$span(class = "ch-title", " ", title),
                     if (!is.null(scope)) scope_chip(scope), ...)

# Scope chip for a card header whose scope differs from its neighbours: "site"
# reads "This site · <code>" (the server fills .scope-site-code on each load),
# "network" reads "All <n> sites" from the bundled site index.
scope_chip <- function(scope = c("site", "network")) {
  scope <- match.arg(scope)
  if (scope == "network") {
    n <- if (exists("SITE_INDEX") && !is.null(SITE_INDEX)) nrow(SITE_INDEX) else NA_integer_
    return(tags$span(class = "scope-chip scope-network",
                     if (is.na(n)) "All sites" else sprintf("All %d sites", n)))
  }
  tags$span(class = "scope-chip scope-site", "This site \u00B7 ",
            tags$span(class = "scope-site-code"))
}

# Footer suite directory, built from SUITE_APPS (global.R). The current app is
# marked and not linked; the others open their cover pages.
suite_directory_nav <- function(apps = SUITE_APPS) {
  if (is.null(apps) || !nrow(apps)) return(NULL)
  tags$nav(class = "suite-dir", `aria-label` = "NEON Explorer Suite directory",
    tags$ul(class = "suite-dir-list",
      lapply(seq_len(nrow(apps)), function(i) {
        tags$li(if (isTRUE(apps$is_self[i]))
          tags$span(class = "suite-dir-self", `aria-current` = "page", apps$name[i])
        else
          tags$a(href = apps$cover_url[i], target = "_blank", rel = "noopener", apps$name[i]))
      })))
}

# Footer data line: the NEON citation (DOI and licence linked) when bundle
# metadata exists; without it, a plain product + licence line stands in, so the
# licence shows once either way.
footer_provenance <- function(meta = BUNDLE_META) {
  cite <- neon_citation_tag(meta, class = "ddl-footer-cite")
  tagList(
    cite,
    p(style = "font-size:12px",
      if (is.null(cite)) tagList(
        "Data: NEON Small Mammal Box Trapping (DP1.10072.001), licensed ",
        tags$a(href = "https://creativecommons.org/licenses/by/4.0/", target = "_blank", rel = "noopener", "CC BY 4.0"),
        ". "),
      "Not affiliated with NEON, Battelle, or the NSF. An educational data-exploration tool."))
}

# one rarity-tier badge (used in the visible legend + popovers)
tier_badge <- function(label) {
  m <- rarity_meta(label)
  tags$span(class = "tag-badge",
    style = sprintf("background:%s;border-color:%s;color:#fff", m$color, m$color),
    paste(m$icon, label))
}

# the rarity key, reused in the legend strip and the help dialog
rarity_key_items <- list(
  c("Legendary", "15+ captures"), c("Epic", "10–14"), c("Rare", "6–9"),
  c("Uncommon", "3–5"), c("Common", "1–2")
)

# The Connect landing is a compact echo of the public Living Poster. The map
# remains the functional start; this first frame supplies the same invitation,
# suite route, artwork, and scientific boundary before the controls.
small_mammal_poster <- function(show_cta = TRUE) {
  tags$section(
    class = "smt-poster",
    `aria-labelledby` = "smt-poster-title",
    div(class = "smt-poster-copy",
      div(class = "smt-poster-topline",
        div(class = "smt-poster-brand", "Desert Data Labs"),
        tags$nav(
          class = "smt-poster-nav", `aria-label` = "NEON Explorer Suite",
          tags$a(
            class = "smt-poster-suite-link",
            href = "https://tgilbert14.github.io/NEON-Driver-Cascade/",
            "Whole suite: ", tags$strong(tags$span(class = "atlas-name-long", "NEON Cross-Product "), "Response Atlas"),
            tags$span(`aria-hidden` = "true", " ↗")
          )
        )
      ),
      div(class = "smt-poster-app", "NEON Small Mammal Tracker · unofficial"),
      h1(id = "smt-poster-title", `aria-label` = "Who moves after dark?",
         tags$span("Who moves"), " ", tags$em("after dark?")),
      p(class = "smt-poster-promise",
        "Meet the tiny lives reshaping the landscape."),
      if (isTRUE(show_cta))
        tags$a(class = "smt-poster-cta", href = "#site-picker-start",
               onclick = "window.setTimeout(function(){var target=document.getElementById('site-picker-start');if(target){target.focus({preventScroll:true});}},0)",
               "Meet the mammals", tags$span(`aria-hidden` = "true", " ↓")),
      p(class = "smt-poster-note",
        "Public NEON DP1.10072.001 · capture records from sampled trapping grids"),
      # "NEON <release> · data through <Mon YYYY>", only when bundle metadata exists
      local({ pl <- neon_provenance_line()
              if (!is.null(pl)) p(class = "smt-poster-note smt-poster-release", pl) })
    ),
    tags$figure(class = "smt-poster-art",
      tags$picture(
        tags$source(
          type = "image/webp",
          srcset = paste(
            paste0(asset_url("assets/small-mammal-living-poster-840.webp"), " 840w,"),
            paste0(asset_url("assets/small-mammal-living-poster.webp"), " 1672w")
          ),
          sizes = "(max-width: 760px) 100vw, 58vw"
        ),
        tags$img(
          src = asset_url("assets/small-mammal-living-poster.png"),
          alt = paste(
            "Editorial screenprint of a small nocturnal mouse emerging from an",
            "oversized metal box live trap beneath a starry sky."
          ),
          width = "1672", height = "941", fetchpriority = "high",
          decoding = "async"
        )
      )
    )
  )
}

ui <- bslib::page_fillable(
  theme = app_theme,
  title = "NEON Small Mammal Tracker",
  lang = "en",

  # ---- head: fonts, icons, libs, our CSS/JS ------------------------------
  tags$head(
    # Semantic post-deploy health marker. It is present only after R sourced the
    # app UI successfully; the public smoke rejects host error pages and requires
    # this exact marker instead of treating HTTP 200 as a healthy Shiny app.
    tags$meta(name = "ddl-app-ready", content = "small-mammal-tracker-v1"),
    tags$meta(name = "ddl-build", content = BUILD_DIGEST),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    # Rubik = house font; Jura = tag/specimen-ID face (.podium-id, map tag labels).
    # Jura was referenced in server.R + styles.css but never loaded, so IDs fell
    # back to system mono/serif inconsistently across machines. reaver 2026-07.
    # (Jura's heaviest weight is 700; the .podium-id 800 rule substitutes 700.)
    tags$link(rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Rubik:wght@400;500;600;700;800&family=Jura:wght@500;700&display=swap"),
    # ---- vendored JS/CSS libs (www/vendor) with a CDN onerror fallback -------
    # renown/hammer R2: self-host the functional libs so a jsdelivr outage can't
    # break dialogs / confetti / the tour / PNG export. Each local tag carries the
    # jsdelivr URL in data-cdn; the tiny loader below swaps it in IF the local
    # asset 404s (e.g. www/ file missing from the deploy). Local-first keeps head
    # load order so the www/*.js that call Swal/confetti/driver see the globals.
    # Each CDN copy carries its SRI hash in data-sri (sha384 of the pinned CDN
    # file, checked byte-identical to the vendored copy); the fallback only loads a
    # CDN file it can verify, so confetti (a jsDelivr-generated .min file, whose
    # bytes change with the minifier) has no CDN fallback.
    tags$script(htmltools::HTML(paste0(
      "(function(){function fb(el){var u=el.getAttribute('data-cdn'),h=el.getAttribute('data-sri');if(!u||!h)return;",
      "if(el.tagName==='LINK'){var l=document.createElement('link');l.rel='stylesheet';l.integrity=h;l.crossOrigin='anonymous';l.href=u;document.head.appendChild(l);}",
      "else{var s=document.createElement('script');s.integrity=h;s.crossOrigin='anonymous';s.src=u;s.async=false;document.head.appendChild(s);}}",
      "window.__vendorFallback=fb;})();"))),
    tags$link(rel = "stylesheet", href = "vendor/sweetalert2-11.10.0.min.css",
      onerror = "window.__vendorFallback(this)",
      `data-cdn` = "https://cdn.jsdelivr.net/npm/sweetalert2@11.10.0/dist/sweetalert2.min.css",
      `data-sri` = "sha384-QeY5AQZQxuccpv3R7xMnhIyrxSmzwsqI9A8hFrcDhljKd7rfQHZgnTh8gpCM5kWu"),
    tags$script(src = "vendor/sweetalert2-11.10.0.all.min.js",
      onerror = "window.__vendorFallback(this)",
      `data-cdn` = "https://cdn.jsdelivr.net/npm/sweetalert2@11.10.0/dist/sweetalert2.all.min.js",
      `data-sri` = "sha384-5VBAkNWNEnA0Y+L5aWNg6fHumW6MdNSl4unYF6X6pHsXjltAvKa6VxLur8ZAQlzu"),
    tags$script(src = "vendor/confetti-1.9.2.browser.min.js",
      onerror = "window.__vendorFallback(this)",
      `data-cdn` = "https://cdn.jsdelivr.net/npm/canvas-confetti@1.9.2/dist/confetti.browser.min.js"),
    tags$link(rel = "stylesheet", href = "vendor/driver-1.3.1.css",
      onerror = "window.__vendorFallback(this)",
      `data-cdn` = "https://cdn.jsdelivr.net/npm/driver.js@1.3.1/dist/driver.css",
      `data-sri` = "sha384-eyrYgcjChmzD338JTHFZssgJHOqqOZbajet8yZpCw8ESroLDi28BarMEKCImNGHC"),
    tags$script(src = "vendor/driver-1.3.1.iife.js",
      onerror = "window.__vendorFallback(this)",
      `data-cdn` = "https://cdn.jsdelivr.net/npm/driver.js@1.3.1/dist/driver.js.iife.js",
      `data-sri` = "sha384-BhR06AMz62Xn0o53z8itVS1vw4JslNckRFgOTa6/Dob0Agdmbbh8Dr9sDO2h18TO"),
    tags$script(src = "vendor/html-to-image-1.11.11.js",
      onerror = "window.__vendorFallback(this)",
      `data-cdn` = "https://cdn.jsdelivr.net/npm/html-to-image@1.11.11/dist/html-to-image.js",
      `data-sri` = "sha384-UbfRVKN3/elS1r7JcK2FhmPP+KlJ4CvYwbyYD7tH+uTkbT9bNJr9eJeQ0FoFbAgz"),
    tags$link(rel = "stylesheet", href = asset_url("styles.css")),
    tags$script(src = asset_url("app.js")),
    tags$script(src = asset_url("pincards.js")),
    tags$script(src = asset_url("dialog-focus.js")),
    tags$script(src = asset_url("confirm.js"))
  ),
  useShinyjs(),

  # ---- persistent top control bar (theme + help) -------------------------
  # The sidebar is gone in v2: the picker map IS the way to select a site, and
  # its date window now lives on the landing (see the select panel inside the
  # splash). The two controls that have to stay reachable everywhere — the theme
  # toggle and the help dialog — sit in this slim top-right bar above the hero.
  div(class = "top-bar",
    div(class = "top-bar-brand", `aria-label` = "NEON Explorer Suite, Small Mammal Tracker",
      tags$span(class = "tb-mark", `aria-hidden` = "true", "DDL"),
      div(class = "tb-wordmark",
        tags$span(class = "tb-title", "Small Mammal Tracker"),
        tags$span(class = "tb-suite", "NEON Explorer Suite"))),
    div(class = "top-bar-actions",
      actionButton("help",
                   tagList(bs_icon("question-circle"), tags$span(class = "tb-help-label", "How it works")),
                   class = "btn-outline-dark btn-sm tb-help", `aria-label` = "How it works"),
      div(class = "tb-theme",
        tags$span(class = "tb-theme-lab", bs_icon("circle-half")),
        input_dark_mode(id = "colorMode", mode = "light")))
  ),

  # ---- full-screen loading overlay (shown client-side on Load click) -----
  div(id = "loadOverlay", class = "load-overlay",
    div(class = "load-card",
      div(class = "load-spin mascot-spin", MASCOT_MOUSE),
      div(class = "load-title", "Loading site data"),
      div(id = "loadSite", class = "load-site"),
      div(class = "load-bar"),
      div(class = "load-note",
          "Building the leaderboard, maps, and charts.")
    )),

  # ---- main: hero stats + tabs -------------------------------------------
  # (The big gold banner now lives INSIDE the splash/landing — output$splash —
  #  so it shows only on site selection and frees room for the loaded view,
  #  which has its own context bar.)
  uiOutput("heroStats"),

  # "Track an individual" picker — was in the sidebar, now a hidden body block
  # revealed on site load (server: shinyjs::show("indivPickerWrap")). Same ids
  # (indiv, surpriseBtn, bioLinks) so the server logic is untouched.
  hidden(div(id = "indivPickerWrap", class = "indiv-picker-wrap",
    div(class = "ipw-row",
      div(class = "ipw-sel",
        selectizeInput("indiv", label = tagList(bs_icon("search"), " Track an individual"),
                       choices = NULL, width = "100%",
                       options = list(placeholder = "Pick a tagID…"))),
      actionButton("surpriseBtn", tagList(bs_icon("dice-5-fill"), " Surprise me"),
                   class = "btn-outline-dark ipw-surprise")),
    uiOutput("bioLinks")
  )),

  # idle splash before any data is loaded
  # National site-picker splash — built STATICALLY here, not via a server
  # renderUI. The picker map is a leaflet htmlwidget; when it was delivered
  # inside a renderUI it failed to bind on Connect Cloud (the dynamic
  # dependency-deliver → re-bind → shiny:value race), so shinycssloaders spun
  # forever. A STATIC leafletOutput gets its deps in the page <head> at first
  # paint and binds reliably. SITE_INDEX / SPECIES_RANGES / GENUS_GROUPS /
  # species_choices() are globals (global.R, sourced before ui.R). Visibility is
  # toggled via shinyjs show/hide("splash"); the server keeps output$pickerMap
  # + its leafletProxy marker swaps.
  div(id = "splash",
    local({
    idx <- SITE_INDEX
    if (is.null(idx) || nrow(idx) == 0) {
      div(class = "splash splash-map",
        small_mammal_poster(show_cta = FALSE),
        div(id = "site-picker-start", class = "picker-start picker-unavailable", tabindex = "-1",
          h2("The map is taking a field break."),
          p("The site index did not load in this deployment. Reload the page to try again.")))
    } else {
      g_order <- vapply(GENUS_GROUPS, function(g) g$key, character(1))
      grps <- unique(idx[, c("group_key", "group_label", "group_color")])
      grps <- grps[order(match(grps$group_key, g_order)), ]
      has_rate <- "cpue" %in% names(idx)
      legend <- div(class = "picker-legend",
        tags$span(class = "pl-label", "Most-caught family:"),
        lapply(seq_len(nrow(grps)), function(i)
          tags$span(class = "pl-item",
            tags$span(class = "pl-dot", style = sprintf("background:%s", grps$group_color[i])),
            grps$group_label[i])),
        tags$span(class = "pl-label",
          if (has_rate) "Dot size: captures per 100 trap-nights" else "Dot size: captures"))
      ord <- idx[order(idx$name), ]
      # each site's catch as a rate, so the list compares catch, not effort
      list_meta <- if (has_rate)
        sprintf("%s · %s per 100 trap-nights", ord$state,
                ifelse(is.finite(ord$cpue), sprintf("%.1f", ord$cpue), "–"))
        else sprintf("%s · %s caps", ord$state, format(ord$captures, big.mark = ","))
      fallback <- tags$details(class = "picker-list",
        tags$summary(class = "picker-list-summary",
          tags$span(class = "pls-label", bs_icon("list-ul"),
                    tagList(" Browse all ", nrow(ord), " sites")),
          tags$span(class = "pls-chevron", bs_icon("chevron-down"))),
        div(class = "picker-list-grid",
          lapply(seq_len(nrow(ord)), function(i)
            tags$a(class = "picker-list-link", href = "#",
              onclick = sprintf("smtLoadStart('%s \\u00b7 loading\\u2026');Shiny.setInputValue('pickFromList','%s',{priority:'event'});return false;",
                                gsub("'", "\\\\'", ord$name[i]), ord$site[i]),
              tags$b(ord$site[i]), sprintf(" · %s ", ord$name[i]),
              tags$span(class = "pll-meta", list_meta[i])))))
      has_species <- !is.null(SPECIES_RANGES) && nrow(SPECIES_RANGES) > 0
      div(class = "splash splash-map",
        small_mammal_poster(),
        div(id = "site-picker-start", class = "picker-start", tabindex = "-1",
          div(class = "picker-start-kicker", "Choose a place"),
          h2("Where should we look tonight?")),
        if (has_species) div(class = "picker-mode",
          radioButtons("pickMode", NULL, inline = TRUE,
            choiceNames = list(tagList(bs_icon("geo-alt-fill"), " By site"),
                               tagList(bs_icon("bezier2"), " By species")),
            choiceValues = c("site", "species"), selected = "site")),
        conditionalPanel("input.pickMode != 'species'", legend),
        if (has_species) conditionalPanel("input.pickMode == 'species'",
          div(class = "range-controls",
            selectizeInput("rangeSpecies", label = NULL, width = "100%",
              choices = species_choices(),
              options = list(placeholder = "Pick a species to map its range…")),
            uiOutput("rangeSummary"))),
        # recently-viewed tap-chips (delighter): rendered server-side from the
        # localStorage ring buffer, sitting just above the picker map so a
        # returning visitor can jump straight back without hunting the map.
        uiOutput("recentsStrip"),
        div(class = "picker-map-wrap",
          spin(leafletOutput("pickerMap", height = "560px"), img = "rat1.gif"),
          div(class = "picker-map-hint", bs_icon("hand-index-thumb"),
              " Drag to pan · scroll to zoom · Alaska & Puerto Rico are out there too")),

        # ---- relocated select panel (was the sidebar) ----------------------
        # The same input ids the server's cascade + load path depend on
        # (stateSel, site, dateRange, provisional, loadBtn). Tapping a dot is the
        # primary path; this panel is the by-name path and the place to narrow
        # the date window before loading. Same ids, so server.R is untouched.
        div(class = "select-panel",
          div(class = "sp-head", bs_icon("sliders"),
              " Or pick a site by name, and set the date window"),
          div(class = "sp-row",
            div(class = "sp-field",
              selectInput("stateSel", label = tagList(bs_icon("geo-alt-fill"), " State"),
                          choices = NULL, width = "100%")),
            div(class = "sp-field",
              selectInput("site", label = tagList(bs_icon("pin-map-fill"), " Site"),
                          choices = NULL, width = "100%")),
            div(class = "sp-field sp-field-date",
              dateRangeInput("dateRange", label = tagList(bs_icon("calendar3"), " Date window (all years by default)"),
                             format = "yyyy-mm", startview = "year",
                             start = as.Date("2013-01-01"), end = Sys.Date()))),
          uiOutput("siteBio"),
          div(class = "prov-toggle",
            checkboxInput("provisional",
              tagList("Include ", tags$b("provisional"), " (newest, unpublished) data"), value = FALSE),
            div(class = "prov-hint", "Off = the curated bundle (instant). On = a live fetch that adds NEON's latest provisional records.")),
          actionButton("loadBtn", tagList(bs_icon("globe-americas"), " Explore this site"),
                       class = "btn-primary btn-lg load-btn sp-load", onclick = "smtLoadStart()")),

        div(class = "picker-actions",
          actionButton("compareBtn", tagList(bs_icon("bar-chart-steps"), " Compare two sites"),
                       class = "btn-outline-dark btn-lg")),
        div(class = "picker-tour",
          tags$a(href = "#", onclick = "smtTour();return false;",
                 bs_icon("signpost-2"), " Take a 30-second tour")),
        fallback)
    }
  })),

  div(id = "mainTabsWrap", class = "main-tabs-wrap",
    navset_card_tab(id = "tabs",

      nav_panel(
        title = tagList(bs_icon("compass"), " Overview"),
        value = "overview",
        # quick-jump buttons to the best parts (Girth-style home navigation)
        div(class = "home-nav",
          actionButton("goPopulation", tagList(bs_icon("graph-up-arrow"), div("Population"),  tags$small("abundance & richness")),       class = "home-btn"),
          actionButton("goCommunity", tagList(bs_icon("bar-chart-line-fill"), div("Community"), tags$small("who's out there & when")),   class = "home-btn"),
          actionButton("goDossier", tagList(bs_icon("person-vcard"),   div("Track an animal"), tags$small("open any one's dossier")),    class = "home-btn home-btn-star"),
          actionButton("goSizeLab", tagList(bs_icon("rulers"),         div("Size Lab"),       tags$small("body-size map + QC cards")),  class = "home-btn"),
          actionButton("goRange",   tagList(bs_icon("fire"),           div("Home range"),     tags$small("heatmap + replay of a star")), class = "home-btn"),
          actionButton("goMap",     tagList(bs_icon("map-fill"),       div("Plot map"),       tags$small("species across the site")),  class = "home-btn"),
          actionButton("goFame",    tagList(bs_icon("trophy-fill"),    div("Hall of Fame"),   tags$small("rank every individual")),      class = "home-btn")
        ),
        # lead with the awesome plot — species composition, most common first
        card(full_screen = TRUE,
          card_head("collection", "Species of this site, most common first",
            info_pop("Species composition",
              p("Bar length is the number of ", tags$b("individuals"), " (distinct animals) each species contributed; the label repeats that count."),
              p("Each species keeps its own ", tags$b("identity colour"), " (the same hue it has in the plot map and community charts); hover a bar for its captures-per-individual, a \"trap-happiness\" cue."),
              p("Top 14 shown. Untagged captures are on the hover. Counts are handled animals with a species-level ID at this site and window (genus-only “sp.” records left out); the chart shows relative composition here, ", tags$b("not"), " absolute density or a cross-site total. A year with more trap-nights contributes more animals to the pooled count."))),
          uiOutput("speciesBarInsight"),
          div(class = "chart-hint", bs_icon("hand-index-thumb"), " Tap a bar for that species' full breakdown."),
          spin(plotlyOutput("speciesBar", height = "440px")),
          chart_caption("Distinct ear-tagged individuals per species, pooled over the window; years with more trap-nights weigh more. ", sampling_link())),
        # the plain-English story sits underneath
        card(
          card_head("stars", "The story so far",
            info_pop("The story so far",
              p("Written automatically from this site's bundled records for the chosen window."))),
          uiOutput("siteInsights")),
        h4(class = "section-title", bs_icon("binoculars"), " Who you'll meet"),
        uiOutput("meetLocals")
      ),

      nav_panel(
        title = tagList(bs_icon("graph-up-arrow"), " Population"),
        value = "population",
        div(class = "tab-head",
          div(class = "tab-head-text",
            h4("Population signals"),
            p("How abundant the small mammals are here and how that's changing: a detection-corrected estimate alongside two indices (MNKA, catch-per-effort), the environmental drivers the population tracks, and whether trapping ran long enough to find every species."))
        ),
        # the site's stated climate driver leads; the monthly scan below is for exploring
        uiOutput("climateDriver"),
        conditionalPanel("output.hasEnv == true",
          card(full_screen = TRUE,
            card_head("bar-chart-steps", "Explore other timings",
              info_pop("Driver comparison",
                p("For every co-located driver, we scan lags 0–12 months and keep the ", tags$b("strongest correlation"), " with monthly catch-per-effort."),
                p("Bars show that best correlation (sign = direction); the label is the lag at which it peaks. A long bar is a lead to look at. It does not name this site's main driver; that is the card above, which is stated before any test."),
                p(tags$b("Reading the r-value:"), " r runs from -1 to +1 and measures how tightly two things move together: near the ends they rise and fall in near-lockstep, near 0 they barely relate. The ", tags$b("sign is the direction"), ": “+” means more driver → more animals, “−” means more driver → fewer."),
                p("It is ", tags$b("not"), " the percentage of the population explained; that is ", tags$b("r²"), climate_nbsp(", the square of r (so r = -0.50 means about a quarter, 0.25, of the month-to-month swings line up). With only a handful of months and many lags scanned, read r as a "), tags$b("lead worth a closer look"), ", not a proven cause."),
                p(class = "pop-caveat", bs_icon("exclamation-triangle"),
                  " A longer bar isn't proof of cause: drivers correlate with each other, and scanning many lags can flag a strong match by chance. Treat this as a ranking of leads to investigate."))),
            uiOutput("envCorrNote"),
            spin(plotlyOutput("envDriverRank", height = "300px")),
            chart_caption("Each bar is one co-located NEON driver's ", tags$b("strongest"), " deseasonalised correlation (r) with monthly catch-per-effort, scanned over lags 0–12 months and kept at its best lag; both series have their calendar-month climatology removed first, so r reflects year-to-year anomalies, not the shared summer cycle. A calendar month trapped in only one year at a site is left out, because there is no usual level to compare it with. Requires ≥8 month-matched points. Bars are sorted by strength |r|; left of 0 = inverse (more driver → fewer animals). These are a ", tags$b("ranking of leads"), ", ", tags$b("not"), " independent evidence and ", tags$b("not"), " proof of cause: drivers co-vary and best-of-many-lags scanning can flag a chance match. r² (not r) is the share of variance shared."),
            div(class = "env-pick-hint",
              bs_icon("arrow-down-circle"),
              " Pick a driver just below to overlay it on the ", tags$b("population trend"),
              " and watch the abundance rise and fall with it."))),
        # "Compare with environment" lives right above the abundance chart it
        # overlays (moved off the sidebar, then down here next to its target).
        # Hidden until the site has env data; choices + show/hide driven by id.
        hidden(div(id = "envPickerWrap", class = "env-pop-bar",
          div(class = "env-pop-row",
            div(class = "env-pop-sel",
              selectInput("envLayer",
                label = tagList(bs_icon("cloud-drizzle-fill"), " Compare with environment",
                  info_pop("Environmental overlays",
                    p("Overlay a co-located NEON data product, measured at ", tags$b("this same site"),
                      ", behind the population & seasonality charts to see what the booms and busts track."),
                    tags$ul(
                      tags$li(tags$b("Precipitation"), ": the rain pulse that feeds desert seed crops"),
                      tags$li(tags$b("Air temperature"), ": thermal limits on activity & plant growth"),
                      tags$li(tags$b("Plants flowering"), ": the annual seed-crop precursor granivores key on"),
                      tags$li(tags$b("Green-up (leaf-out)"), ": forage & cover, and an early precip-pulse proxy"),
                      tags$li(tags$b("Plants fruiting"), ": a near-direct food-supply signal (mast at forest sites)")),
                    p("Picking a layer shows it at its ", tags$b("most-correlated lag"), " by default; use the ", tags$b("lag"), " slider to shift the driver forward in time and explore other lags: a rain pulse can take months to become a rodent boom (the classic desert ", tags$em("pulse–reserve"), " response; Noy-Meir 1973; Brown & Ernest 2002)."),
                    p(class = "pop-caveat", bs_icon("exclamation-triangle"),
                      tags$b(" These overlays show correlation, not proof of cause."),
                      " Drivers are often correlated with each other (warm months are also dry months), so read a strong match as a lead to investigate, not a settled mechanism."))),
                choices = c("None" = "none"), width = "100%")),
            div(id = "envLagWrap", class = "env-pop-lag",
              sliderInput("envLag", tagList(bs_icon("hourglass-split"), " Lead time (months)"),
                          min = 0, max = 12, value = 0, step = 1, width = "100%"),
              div(class = "env-lag-hint", "0 = same month · 3 = driver 3 months earlier"))),
          uiOutput("envSourceNote")
        )),
        card(full_screen = TRUE,
          card_head("incognito", "Detection-corrected abundance", scope = "site",
            info_pop("Detection-corrected abundance", placement = "left",
              p("Traps miss animals. On NEON's ", tags$b("multi-night bouts"), " (pathogen grids run ~3 nights in a row), the ", tags$b("recaptures"), ", animals caught more than once in the same bout, tell us how many we ", tags$em("didn't"), " catch, so we can estimate the true number present."),
              p("The ", tags$span(style="color:#0C234B;font-weight:700", "navy line + band"), " is the estimated abundance N̂ per sampled grid with a 95% interval; the ", tags$span(style="color:#6b7a89;font-weight:700", "grey line"), " is MNKA (minimum known alive) per grid. The gap between them ", tags$em("is"), " the detection correction. Each month is the ", tags$b("mean per estimable grid"), " (two bouts on one plot in a month are averaged first), so the line does not rise just because more grids were trapped. The line breaks where the usual nights per bout (the most common k that month) change, where the grid size changes (a dashed line; SRER's grids went from 100 traps to 49 in May 2017, so per-grid values before and after are not comparable) and across more than two months without an estimable month."),
              p("When a driver leads this population (per the ranking above), its monthly value is overlaid here at that best lag (right axis). The driver was scored against catch per effort; it is shown here for context."),
              tags$ul(
                tags$li(tags$b("k ≥ 3 nights"), " → Schnabel estimator; ", tags$b("k = 2"), " → Chapman. Single-night grids can't be estimated (that's what MNKA/CPUE are for). Bouts (and the single-night share) are trapping bouts counted from trapped nights, including bouts that caught nothing."),
                tags$li("Only real ear tags count as marks. NEON gives an untagged capture a one-time placeholder ID, so each untagged capture is added once as a known-alive animal, never as a mark. An animal that dies in the trap leaves the marked pool. Untagged captures are mostly shrews at eastern sites (ABBY 88% Sorex, HARV 48% Blarina) and escaped heteromyids at desert sites; an untagged animal caught again on a later night counts again, so that part of N̂ can run high."),
                tags$li("p̂ is the ", tags$b("per-night detection probability"), " (Model M0) of the ear-tagged animals: the share of present animals we'd expect to catch on any one night."),
                tags$li("We hide the estimate when there are ", tags$b("fewer than 3 within-bout recaptures"), ", too few to be stable."),
                tags$li("Each bout's 95% limits are Poisson limits on its recapture count (Krebs 1999); a month with one bout keeps that bout's limits, and a month with several bouts gets a log-normal interval (Chao 1989) on the monthly mean, never below MNKA (lo = MNKA, hi = the larger of N̂ and the mean bout upper limit when that interval is undefined)."),
                tags$li("N̂ is ", tags$b("animals per sampled grid"), ", ", tags$em("not"), " a per-hectare density; a true density needs spatially-explicit capture-recapture (SECR), which a single 10×10 grid per plot can't support, so we deliberately decline it.")),
              p(tags$em("The math assumes the population didn't change over the bout and every animal is equally catchable; real animals aren't, so read this as a defensible index, not a census. Schnabel 1938; Chapman 1951; Otis et al. 1978."))),
            div(class = "detect-head-right",
              conditionalPanel("output.detectTempActive == true",
                div(class = "temp-unit-toggle", title = "Temperature units",
                  radioButtons("tempUnit", NULL, c("°F" = "F", "°C" = "C"),
                               selected = "F", inline = TRUE))),
              tags$span(class = "card-hint", "navy = estimate · grey = known alive"))),
          uiOutput("detectHead"),
          spin(plotlyOutput("detectPlot", height = "400px")),
          chart_caption("Animals estimated present per sampled grid each month (N̂, navy, with a 95% interval) beside MNKA per grid (grey); the line breaks where nights per bout or the grid size change. ", sampling_link()),
          uiOutput("detectNote")),
        layout_columns(col_widths = c(7, 5),
          card(full_screen = TRUE,
            card_head("people-fill", "MNKA & catch-per-effort, by plot", scope = "site",
              info_pop("MNKA & CPUE",
                p(tags$b("MNKA"), " (Minimum Number Known Alive) counts how many individuals were ", tags$em("known"), " to be alive each month: caught that month, or before ", tags$em("and"), " after. A transparent abundance index (Krebs 1966)."),
                p("The dotted grey line (", tags$b("right axis"), ") is ", tags$b("catch per effort"), ": captures per 100 ", tags$b("trap-nights"), ". A trap-night is one trap set out for one night, computed from ", tags$em("this site's own data"), " (the actual traps set × the nights they ran), so a smaller grid or fewer nights doesn't skew it, and it does ", tags$em("not"), " assume a fixed 100-trap grid. Sprung or disturbed traps count as half a trap-night (Nelson & Clark 1973)."),
                p("It's a relative-abundance ", tags$b("index"), " for following trends at this site. It is not a population estimate and not a fair comparison between sites, because how easily animals are caught differs by habitat. The detection-corrected abundance card is the place to compare sites."),
                p("Marker size tracks that month's trap-nights. Hollow markers are edge months, where MNKA is biased low; grey hollow markers are months with a grid night NEON marks incomplete. Lines break across gaps of more than two months; a shaded band marks a gap in trapping and a dashed line a change in how the site was trapped. SRER's grids went from 100 traps to 49 in May 2017, so per-plot MNKA before and after is not comparable; the catch rate per trap-night is."))),
            uiOutput("mnkaInsight"),
            spin(plotlyOutput("mnkaPlot", height = "440px")),
            chart_caption("Individuals known alive per plot each month (MNKA, left axis) and captures per 100 trap-nights for the whole site (dotted, right axis). ", sampling_link())),
          card(full_screen = TRUE,
            card_head("graph-up", "Species accumulation",
              info_pop("Species accumulation",
                p("As more trapped months accumulate, how many ", tags$b("species"), " have been found? When the curve flattens, you've probably found them all. Genus-only IDs (\"X sp.\") are excluded so an unidentified catch isn't counted as its own species."),
                p("The dashed ", tags$b("Chao1"), " line is a ", tags$b("bias-corrected minimum estimate"), " of true richness, a floor that includes species not yet caught, shown with a 95% interval. When ", tags$em("doubletons"), " (species caught as exactly 2 individuals) are scarce it's unstable and flagged as a lower bound (Chao 1987; Gotelli & Colwell 2001)."),
                p("The curve is the mean of 100 random orderings of the months with a capture, with a ±1 SD envelope (Gotelli & Colwell 2001). The gap to Chao1 is richness that may remain ", tags$b("uncaught"), ", not a count of known species. A month counts once whatever its effort, so a month with more trap-nights adds more chances to find a species."))),
            uiOutput("accumInsight"),
            spin(plotlyOutput("accumPlot", height = "440px")),
            chart_caption("Species found as trapped months accumulate, with Chao1 as a minimum estimate of true richness; pooled over the window, so years with more trap-nights weigh more. ", sampling_link()))
        ),
        conditionalPanel("input.envLayer && input.envLayer != 'none'",
          card(full_screen = TRUE,
            card_head("bullseye", "Environmental response · catch-per-effort vs the driver",
              info_pop("Response scatter",
                p("Each point is one month: its ", tags$b("catch per 100 trap-nights"),
                  " against the value of the selected environmental driver (with your ",
                  tags$b("lag"), " applied)."),
                p("A rising cloud means more animals when the driver is high; the dashed line is an OLS fit. This is the same signal as the correlation banner above, shown as a shape so you can spot thresholds or saturation."))),
            spin(plotlyOutput("envScatter", height = "420px")),
            chart_caption("Each point is one month: its ", tags$b("catch per 100 trap-nights"), " against the selected driver's value at the chosen lag. A dashed OLS line is drawn ", tags$b("only"), " where the link is defensible (≥8 month-matched points ", tags$b("and"), " |r| ≥ 0.3); otherwise the panel says so and draws none. Points are coloured by year. This is the same signal as the correlation banner shown as a shape, to reveal thresholds or saturation; it is a within-site ", tags$b("correlation"), ", ", tags$b("not"), " a fitted causal dose-response.")))
      ),

      nav_panel(
        title = tagList(bs_icon("bar-chart-line-fill"), " Community Pulse"),
        value = "community",
        div(class = "tab-intro", bs_icon("info-circle"),
            "The whole community for this site & window, not one animal. Hover any chart for details."),
        card(card_head("gender-ambiguous", "Who's out there · sex & age structure",
               info_pop("Sex & age", p("The ", tags$b("sex"), " and ", tags$b("life-stage"), " breakdown of every handled animal. The number in the middle is the total handled."))),
             layout_columns(col_widths = c(6, 6),
               tagList(spin(plotlyOutput("sexDonut", height = "300px"), img = "rat1.gif"),
                 chart_caption("Share of ", tags$b("distinct individuals"), " by field-recorded sex (one modal sex per animal, so a much-recaptured animal is counted once). Centre number = total handled individuals. “Unknown” is animals never confidently sexed; it ", tags$b("is"), " the sexing-coverage disclosure, not a dropped slice. A composition of who was ", tags$b("caught and handled"), ", ", tags$b("not"), " the true population sex ratio (sexes can differ in trappability).")),
               tagList(spin(plotlyOutput("ageDonut", height = "300px"), img = "rat1.gif"),
                 chart_caption("Share of ", tags$b("distinct individuals"), " by modal life stage (juvenile / subadult / adult). Centre number = total handled individuals. “Unknown” is animals never staged, kept as its own slice so it reads as staging coverage, not a silent drop. Denominator is distinct individuals, matching the sex donut and diversity card; it shows the ", tags$b("handled"), " age structure, ", tags$b("not"), " a corrected population age distribution.")))),
        card(full_screen = TRUE,
          card_head("diagram-3-fill", "Diversity profile · effective number of species", scope = "site",
            info_pop("Hill numbers",
              p("Three views of diversity, all in the same intuitive unit, an ", tags$b("effective number of species"), ", indexed by ", tags$em("q"), ", how much rare species count:"),
              tags$ul(
                tags$li(tags$b("q = 0"), " · plain ", tags$b("species richness"), " (every species counts equally)."),
                tags$li(tags$b("q = 1"), " · ", tags$b("exp(Shannon)"), ": the effective number of ", tags$em("common"), " species."),
                tags$li(tags$b("q = 2"), " · ", tags$b("inverse Simpson"), ": the effective number of ", tags$em("dominant"), " species.")),
              p("They always shrink (q0 ≥ q1 ≥ q2). When q1 sits close to q0 the community is ", tags$b("even"), "; when it drops far below, a few species ", tags$b("dominate"), "."),
              p(tags$em("Abundance = distinct ear-tagged individuals per species, so a much-recaptured animal isn't counted twice and an untagged capture is not an animal. Hill 1973; Jost 2006; Chao et al. 2014.")),
              p("Species-level IDs only. A within-site ", tags$b("diversity structure"), ", ", tags$b("not"), " a cross-site diversity ranking: it isn't coverage-standardised, so a window with more trap-nights finds more rare species."))),
          uiOutput("hillInsight"),
          layout_columns(col_widths = c(7, 5),
            spin(plotlyOutput("hillPlot", height = "260px")),
            uiOutput("hillNote")),
          chart_caption("Effective number of species at q = 0, 1 and 2 from distinct ear-tagged individuals per species, pooled over the window; years with more trap-nights weigh more. ", sampling_link())),
        card(full_screen = TRUE,
          card_head("activity", "Captures over time · by species",
            info_pop("Captures over time",
              p("Each point is one species' ", tags$b("captures per 100 trap-nights"), " that month, across ", tags$b("all plots"), " by default. Use the ", tags$b("plot picker"), " to drill into a single plot."),
              p("The trap-nights are every trap set in that scope that month, whatever it caught, so a month with more traps or more grids does not read as more animals. Hover for the raw captures and trap-nights; a bigger point had more trap-nights. Lines break across gaps of more than two months."),
              p("A species is drawn only where it totals 5 or more captures over the window. Captures are handling events, not distinct animals: one much-recaptured individual lifts a line repeatedly."))),
          div(style = "max-width: 280px; margin: 0 2px 8px;",
            selectInput("plotTrendPlot", tagList(bs_icon("pin-map"), " Show plot"),
                        choices = c("All plots (site total)" = "all"), width = "100%")),
          spin(plotlyOutput("plotTrend", height = "440px")),
          chart_caption("Captures per 100 trap-nights by species and month, for all plots or the plot picked above; raw captures and trap-nights are on the hover. Grey bands are months with no trapping. ", sampling_link())),
        card(full_screen = TRUE,
          card_head("rulers", "Body-size profile · weight distribution by species",
            info_pop("Body-size profile",
              p("A ", tags$b("violin"), " for each species shows the spread of ", tags$b("adult"), " body weights, one mean weight per individual (so a much-recaptured animal isn't counted many times), wide where many animals fall, with a line at the mean. Species with at least 8 weighed adults are shown."),
              p("Species are ordered lightest → heaviest (log scale, since a pocket mouse and a woodrat differ ~30×)."),
              p("If you've opened an individual's dossier, a ", tags$span(class="sw-gold", "gold diamond"), " marks where it sits in its species."))),
          spin(plotlyOutput("sizeViolin", height = "420px")),
          chart_caption("Each violin is the distribution of adult ", tags$b("body weight"), " (grams, log axis) for one species, widest where weights cluster, with a line at the mean. One weight per ", tags$b("individual"), " (its own mean across captures), so a much-recaptured animal isn't counted many times; species with ", tags$b("≥ 8"), " weighed adults are shown, ordered lightest to heaviest. Adults only: pooling juveniles and subadults would smear the profile. It's the spread of ", tags$b("handled"), " animals' sizes, ", tags$b("not"), " a body-condition index (in these desert rodents mass barely tracks length).")),
        card(full_screen = TRUE,
          card_head("rulers", "Body measurements by species (adults)",
            info_pop("Measurements by species",
              p("The field measurements NEON records, summarised per species: the ", tags$b("median"), " with the ", tags$b("5th–95th-percentile range"), " (a typical-adult envelope) and the number of records (", tags$b("n"), ")."),
              p("A small ", tags$span(class = "mz-flag", "⚠"), " marks a measure that contains an ", tags$b("extreme value"), " beyond that range, likely a data-entry error (e.g. a 357 g kangaroo rat). The value is ", tags$b("kept in the data"), " for your QC but is excluded from the median and the range; hover or select the ⚠ for the raw min–max."),
              p(tags$b("Adults only"), ": juveniles and subadults are much lighter and shorter, so pooling growth stages would inflate the range and pull the median; restricting to staged adults gives a \"typical adult size\" that means something."),
              p(tags$b("Weight"), " and ", tags$b("hindfoot length"), " are taken at nearly every handling; ", tags$b("tail"), " and ", tags$b("ear"), " are measured far less often, so those cells are blank (", tags$b("–"), ") for species with fewer than 3 records."),
              p(tags$em("Median + percentile range, not a \"mode\": for a continuous measurement the median and spread are the summary that fits. A species' mean weight and the \"heaviest species\" call shown elsewhere need ≥8 staged adults, or they're withheld as too noisy. Counts confirmed species-level IDs only.")))),
          spin(DT::DTOutput("speciesMeas")),
          chart_caption("Field measurements NEON records, per species: each cell is the ", tags$b("median"), " with a ", tags$b("5th–95th-percentile"), " envelope (a typical-adult band) and the record count (", tags$b("n"), "). Adults with a species-level ID only; a measure needs ", tags$b("≥ 3"), " records or its cell reads “–” (so tail and ear, taken far less often than weight and hindfoot, are often blank). An amber ⚠ marks a value beyond median ± 5·MAD, a likely data-entry error, ", tags$b("kept"), " in the data for your QC but excluded from the median and the range. A robust summary of ", tags$b("handled adults"), ", ", tags$b("not"), " a population size distribution.")),
        card(
          card_head("hourglass-split", "How long do they live? · longest confirmed alive",
            info_pop("Longest confirmed alive",
              p("The ", tags$b("longest we confirmed an individual alive"), ": its age at last capture (a conservative age at first capture, plus how long we tracked it). Shown per species where at least ", tags$b("5"), " individuals were each caught ", tags$b("3+ times"), "."),
              p("It's a ", tags$b("floor, not a lifespan"), ": animals still alive or that left the grid aren't counted (one not seen again is ", tags$em("presumed gone: death or dispersal"), ", never assumed dead), and the record only spans the years sampled here. NEON keeps a tag on an animal for life and doesn't recycle tag numbers, so a multi-year career is a ", tags$b("real recapture span"), ", not a tag mix-up; true lifespan is simply longer than what we caught."),
              p("Because it's the ", tags$b("single longest-tracked individual"), ", species we trap more often reach higher floors just from having more chances, so read each as its own floor, ", tags$b("not a ranking"), " of which species lives longest."),
              p("A model-based estimate from apparent survival (the gold-standard mark-recapture approach) is deliberately ", tags$b("not shown"), ": it needs an offline-validated capture-session model and would over-claim on this data."),
              p(tags$em("Captive maxima (where shown) are from the AnAge database and run several times the wild value, a sanity ceiling, not an expectation."))) ),
          uiOutput("lifespanBanner")),
        card(full_screen = TRUE,
          card_head("calendar-heart", "Breeding phenology · when the population reproduces",
            info_pop("Breeding phenology",
              p("By calendar month, the share of adults that are ", tags$b("reproductively active"), ":"),
              p(tags$span(style="color:#2f7fb5", "● breeding males"), " (scrotal) and ",
                tags$span(style="color:#c2255c", "● reproductive females"), " (pregnant or lactating)."),
              p("Peaks reveal the breeding season; the dip shows the off-season."))),
          uiOutput("phenoInsight"),
          spin(plotlyOutput("phenoPlot", height = "320px")),
          chart_caption("By calendar month, the share of each sex that is ", tags$b("reproductively active"), ": blue is ", tags$b("adult males scrotal"), ", pink is ", tags$b("adult females pregnant or lactating"), ", each a percentage of its ", tags$b("own"), " sexed-adult denominator that month, so the two curves are not summed or compared as one pool. One reproductive read per individual per month (a recaptured animal counts once); a month with fewer than ", tags$b("5"), " sexed adults of that sex is left blank rather than drawn from a thin count. A seasonal ", tags$b("timing"), " signal from handled animals, ", tags$b("not"), " a per-female litter or recruitment rate."))
      ),

      nav_panel(
        title = tagList(bs_icon("rulers"), " Size Lab"),
        value = "sizelab",
        div(class = "tab-head",
          div(class = "tab-head-text",
            h4("Body-size lab · every individual on one map",
               info_pop("Body-size lab",
                 p("Every individual NEON tagged here is a ", tags$b("dot"), ", placed by its ",
                   tags$b("hind-foot length"), " (x) and ", tags$b("weight"), " (y) and coloured by ",
                   tags$b("species"), ", like a height-vs-weight recruiting board, but for rodents."),
                 p(tags$b("Tap a dot"), " to pin its card; drag the card around, resize it from the corner, and ",
                   tags$b("download the chart with the cards still on it"), ". Tap ", tags$b("“Open QC history card”"),
                   " on a card for that animal's every-capture measurements + automatic data-quality flags."),
                 p(class = "caveat", bs_icon("exclamation-triangle"),
                   " This is a ", tags$b("morphometric / QC map, not a body-condition index"),
                   ": in these desert rodents hind-foot length barely predicts mass (r ≈ 0.15), so a dot far from its species' cloud flags an unusual or mis-typed record, not “fitness.”"))),
            p("Each dot is one animal, by hind-foot length × weight, coloured by species. Tap a dot to pin a card; open its QC history card for every capture's measurements and automatic flags, then download any of it.")),
          div(class = "sizelab-controls",
            selectInput("scatterSpecies", tagList(bs_icon("funnel"), " Species"),
                        choices = c("All species" = "all"), selected = "all", width = "230px"),
            selectInput("scatterPlot", tagList(bs_icon("grid-3x3"), " Plot"),
                        choices = c("All plots" = "all"), selected = "all", width = "150px"),
            div(class = "sizelab-adults",
              checkboxInput("scatterAdults", "Adults only", value = FALSE)))
        ),
        card(full_screen = TRUE,
          card_head("bullseye", "Hind-foot length × weight, by species",
            info_pop("Reading this map",
              p("Pick ", tags$b("one species"), " from the filter to add its ",
                tags$b("size–mass fit line"), " (drawn ", tags$em("only"), " where length really predicts mass: n ≥ 15, |r| ≥ 0.3) and ",
                tags$b("median crosshairs"), " that split it into body-shape quadrants."),
              p("The ", tags$span(class = "sw-gold", "gold diamond"),
                " marks the individual you're currently tracking."))),
          div(class = "sizelab-toolbar",
            tags$button(class = "smt-snap-btn", type = "button", onclick = "smtSaveScatter()",
                        bsicons::bs_icon("camera-fill"), " Download (with pinned cards)"),
            tags$button(class = "smt-clear-btn", type = "button", onclick = "smtClearPins()",
                        bsicons::bs_icon("eraser-fill"), " Clear pins"),
            # a11y (WCAG 2.1.1): plotly's SVG dots aren't keyboard-focusable and the
            # modebar is off, so the tap-to-pin crown jewel is pointer-only. This
            # table twin is the keyboard/AT path — the SAME prepped frame the scatter
            # draws, and each row opens the same QC card via qcCardRequest.
            actionButton("bodyTblToggle",
              tagList(bsicons::bs_icon("table"), " View the numbers"),
              class = "smt-clear-btn", `aria-pressed` = "false"),
            tags$span(class = "sizelab-hint", bs_icon("hand-index-thumb"),
                      " interactive · tap a dot to pin its card")),
          div(class = "smt-pinnable",
            spin(plotlyOutput("bodyScatter", height = "540px"), img = "rat1.gif")),
          shinyjs::hidden(div(id = "bodyTblWrap", class = "smt-table-twin",
            div(class = "smt-twin-cap", bs_icon("info-circle"),
                " Every individual on the map, as a table. Pick a row to open its QC history card."),
            DT::DTOutput("bodyScatterTbl"))),
          chart_caption("Each dot is one individual placed at its ", tags$b("mean hind-foot length"), " (mm) and ", tags$b("mean body weight"), " (g), pooled across that animal's captures; colour encodes species. Sub-pixel jitter fans apart animals that round to the same whole-millimetre foot so each stays tappable; the hover and pin card report the true measured means. n is the individuals here with both a weight and a hind-foot reading (the SVG samples 1,500 when more; the table twin lists all). The adult size–mass fit line draws only under “Adults only” and only when n ≥ 15 and |r| ≥ 0.3. A ", tags$b("data-quality map"), " of handled animals, ", tags$b("not"), " a body-condition index.")),
        uiOutput("qcHistoryCard"),
        uiOutput("siteNeonNotes")
      ),

      nav_panel(
        title = tagList(bs_icon("fire"), " Home Range"),
        value = "homerange",
        div(class = "tab-head",
          div(class = "tab-head-text",
            h4("Trap-grid home range",
               info_pop("Trap-grid home range",
                 p("NEON small-mammal plots use a grid of ", tags$b("up to 10×10"), " traps spaced 10 m apart (columns A–J, rows 1–10)."),
                 p(tags$em("Not every plot is the full 10×10:"), " some sites or bouts deploy fewer traps. For example, a reduced grid is used where capture rates are very high. Empty cells here can mean “no trap set” as well as “not caught.”"),
                 p("The ", tags$b("heatmap"), " colors each cell by how many times this animal was caught there; white dots mark the actual capture cells and the gold ✕ is its centre of activity."),
                 p("The ", tags$b("replay"), " animates its captures in order: press ▶ to watch it move."),
                 p(tags$b("Hotspot blur"), " smooths the grid to show its core area."))),
            p("Where on the plot's trap grid this animal kept turning up. Hit play to replay its captures over time.")),
          div(class = "hr-controls",
            div(class = "hr-indiv",
              tags$label(class = "hr-indiv-lab", `for` = "indivHR",
                         tagList(bs_icon("search"), " Tracking")),
              selectizeInput("indivHR", label = NULL, choices = NULL, width = "260px",
                             options = list(placeholder = "Pick an individual…"))),
            div(class = "hr-toggles",
              checkboxInput("blurMode", "Hotspot blur", value = FALSE)))
        ),
        layout_columns(col_widths = c(6, 6),
          card(full_screen = TRUE, card_head("grid-3x3-gap-fill", "Capture heatmap"),
               spin(plotlyOutput("trapHeat", height = "460px"), img = "rat1.gif"),
               chart_caption("Cell colour encodes the ", tags$b("number of captures"), " of this one animal in each 10 m trap cell (columns A–J, rows 1–10); white dots mark its actual capture cells and the gold ✕ is its capture-weighted centre of activity. n is this individual's mapped captures; empty cells can mean “no trap set” as well as “not caught here.” With Hotspot blur on, counts are smoothed into a relative density surface and the colourbar reads “density,” ", tags$b("not"), " captures. A picture of ", tags$b("where it was recaptured"), ", ", tags$b("not"), " a true home-range area.")),
          card(full_screen = TRUE, card_head("play-circle", "Capture replay"),
               spin(plotlyOutput("trapReplay", height = "460px"), img = "rat1.gif"),
               chart_caption("A cumulative replay of this one animal's captures in order; at each frame every capture through that step is drawn at its ", tags$b("real trap coordinate"), ", with marker colour and size encoding ", tags$b("recency"), " (newest capture largest and brightest, older ones fading and shrinking). n is this individual's mapped captures; the connecting line joins successive capture cells in time, it is ", tags$b("not"), " a tracked path between them. It replays ", tags$b("where and when it was caught"), ", ", tags$b("not"), " its actual movement route."))
        )
      ),

      nav_panel(
        title = tagList(bs_icon("map-fill"), " Plot map"),
        value = "map",
        div(class = "tab-head",
          div(class = "tab-head-text",
            h4("Species diversity across the site",
               info_pop("Site map",
                 p("Each circle is a NEON trapping ", tags$b("plot"), ", placed at its real coordinates."),
                 p("Circle ", tags$b("size"), " = total captures there; ", tags$b("color"), " = species (same colors as the charts)."),
                 p("When an individual is selected, its plots get a pulsing ", tags$span(class="sw-gold", "gold ring"), "."),
                 p(tags$b("Recapture movement"), " (toggle, top-right): curved ", tags$span(class="sw-teal", "teal arcs"), " link grids where the same tagged animals were recaptured: thicker = more individuals made that move. It's mark-recapture (\"here, then there\"), ", tags$b("not"), " a tracked route; a selected individual's own moves draw in gold."),
                 p("Hover a circle for its species + counts; switch basemap top-right."))),
            p("Each marker is a plot, sized by captures and colored by species. The selected individual's plots glow gold.")),
          div(class = "map-controls",
            selectInput("view", "Basemap", width = "160px",
                        choices = c("Satellite" = "Esri.WorldImagery",
                                    "Terrain" = "Esri.WorldTopoMap",
                                    "Light" = "CartoDB.Positron",
                                    "Dark" = "CartoDB.DarkMatter")),
            sliderInput("rad_size", "Marker scale", min = .3, max = 2.5, value = 1, step = .1, width = "150px"),
            div(class = "map-flow-toggle",
              checkboxInput("showFlow", tagList(bs_icon("share-fill"), " Recapture movement"), value = FALSE)),
            actionButton("reloadMapBtn", tagList(bs_icon("arrow-clockwise"), " Redraw"),
                         class = "btn-outline-dark btn-sm"))
        ),
        uiOutput("mapInsight"),
        spin(leafletOutput("map", height = "620px"), img = "rat1.gif")
      ),

      nav_panel(
        title = tagList(bs_icon("trophy-fill"), " Hall of Fame"),
        value = "fame",
        div(class = "tab-head",
          div(class = "tab-head-text",
            h4("Capture leaderboard",
               info_pop("How the leaderboard works",
                 p("Every animal NEON caught is ranked by how often it turned up in traps."),
                 p(tags$b("Click any row"), " to open that individual's dossier."),
                 p("Switch ", tags$b("category"), " to re-rank by weight, career length, roaming, or weight-for-its-species (chonk)."),
                 tags$hr(),
                 p(tags$b("Rarity tiers"), " come from total captures:"),
                 lapply(rarity_key_items, function(it)
                   div(class = "pkey", tier_badge(it[1]), tags$span(it[2]))))),
            p("Every individual ranked. Pick a category, then click a row to open its dossier.")),
          div(class = "leader-cats",
            radioButtons("leaderCat", NULL, inline = TRUE,
              choiceNames = list(
                HTML("&#127942; Most caught"), HTML("&#127947; Heaviest"),
                HTML("&#9201; Longest career"), HTML("&#128506; Biggest roamer"),
                HTML("&#129482; Chonkiest")),
              choiceValues = c("captures", "weight", "career", "roam", "chonk"),
              selected = "captures"))
        ),
        # always-visible rarity key so "Epic vs Rare" is never a mystery
        div(class = "rarity-legend",
          tags$span(class = "rl-label", "Rarity"),
          tier_badge("Legendary"), tier_badge("Epic"), tier_badge("Rare"),
          tier_badge("Uncommon"), tier_badge("Common"),
          tags$span(class = "rl-sep", "·"),
          tags$span(class = "rl-label", style = "letter-spacing:0;text-transform:none;",
                    "by total captures (15+ → Legendary)")),
        uiOutput("leaderBanner"),
        uiOutput("famePodium"),
        chart_caption("Capture totals depend on how often a grid was trapped: 3-night pathogen grids and the 6-bout years before 2023 gave more chances. ", sampling_link()),
        div(class = "tab-intro", bs_icon("hand-index-thumb"),
            " Tap any row (or a podium card) to open that animal's dossier: measurements, home range, capture history, and a shareable card."),
        spin(DT::DTOutput("leaderboard")),
        chart_caption("Every ", tags$b("distinct individual"), " at this site ranked by the chosen metric: total captures (default), heaviest weight, career span in days, roam radius, or Chonk percentile; the in-cell bar marks the active metric. Captures, career, and roam are all ", tags$b("trapping-effort dependent"), ": an animal rises by being caught more, which reflects trap layout and grid-nights as much as the animal, so this ranks ", tags$b("who was re-encountered most, not who is fittest or most abundant"), ". The career board hides spatially impossible tag histories; all others show every individual.")
      ),

      nav_panel(
        title = tagList(bs_icon("search"), " Search"),
        value = "search",
        div(class = "tab-head",
          div(class = "tab-head-text",
            h4("Search the network",
               info_pop("Search the network",
                 p("Search every NEON small-mammal site at once, from the bundled data."),
                 p(tags$b("Find a species"), " lists every site where that animal was trapped, sorted by individuals per 1,000 trap-nights, with its peak MNKA per grid, its trap-nights and the years it was caught there."),
                 p(tags$b("Find sites"), " filters sites by how widespread a species is, or by how many species each site has recorded."),
                 p(tags$b("Individuals per 1,000 trap-nights"), " divides the distinct ear-tagged animals of the species by every trap-night set at the site over its record, so a site trapped more often does not rank higher for that alone. How easily animals are caught still differs by habitat."),
                 p(tags$b("Peak MNKA per grid"), " (minimum number known alive) is the most of that species known alive at once on an average trapped grid, in the site's best month. It is a within-site index, not a population count; at SRER it peaked on the 100-trap grids used before May 2017."))),
            p("Look across all NEON sites at once. Find where a species turns up, or which sites are the most species-rich. Pick a result to load that site.")),
          div(class = "search-modes",
            radioButtons("searchMode", NULL, inline = TRUE,
              choiceNames = list(
                HTML("&#128269; Find a species"),
                HTML("&#128205; Find sites")),
              choiceValues = c("taxon", "threshold"),
              selected = "taxon"))
        ),

        # (a) FIND A SPECIES -------------------------------------------------
        conditionalPanel("input.searchMode == 'taxon'",
          card(
            card_head("search", "Find a species across the network", scope = "network"),
            div(class = "search-controls",
              selectizeInput("searchTaxon", "Species",
                choices = NULL, width = "100%",
                options = list(placeholder = "Start typing a species name…",
                               maxOptions = 2000))),
            uiOutput("searchTaxonCaption"),
            conditionalPanel("input.searchTaxon && input.searchTaxon !== ''",
              div(style = "width:100%", DT::DTOutput("searchTaxonTbl")))
          )
        ),

        # (b) FIND SITES (threshold query) -----------------------------------
        conditionalPanel("input.searchMode == 'threshold'",
          card(
            card_head("funnel", "Find sites by a threshold", scope = "network"),
            div(class = "search-controls",
              radioButtons("threshKind", "Query", inline = TRUE,
                choiceNames = list("Species recorded at more than N sites",
                                   "Sites with more than X species"),
                choiceValues = c("widespread", "richness"),
                selected = "widespread"),
              conditionalPanel("input.threshKind == 'widespread'",
                sliderInput("threshN", "Minimum number of sites (N)",
                            min = 1, max = 30, value = 5, step = 1, width = "320px")),
              conditionalPanel("input.threshKind == 'richness'",
                sliderInput("threshX", "Minimum species per site (X)",
                            min = 1, max = 40, value = 10, step = 1, width = "320px"))),
            uiOutput("searchThreshCaption"),
            div(style = "width:100%", DT::DTOutput("searchThreshTbl"))
          )
        )
      ),

      nav_panel(
        title = tagList(bs_icon("person-vcard"), " Dossier"),
        value = "dossier",
        uiOutput("dossierHero"),
        uiOutput("tradingCardWrap"),
        # the charts stay hidden until an animal is picked (server toggles
        # #dossierBody); dossierHero carries the empty-state prompt
        hidden(div(id = "dossierBody",
        layout_columns(col_widths = c(7, 5),
          card(full_screen = TRUE,
            card_head("graph-up", "Measurements through time",
              info_pop("Measurements through time",
                p("Each capture's ", tags$b("weight"), " (navy) and ", tags$b("hind-foot length"), " (cardinal) plotted over time."),
                p("The shaded band is the ", tags$b("middle 50% of adult weights"), " for this species, so you can see whether the animal runs heavy or light against grown adults (juveniles would make the band misleadingly low). The ♦ marks its heaviest capture."))),
            spin(plotlyOutput("measPlot", height = "360px")),
            chart_caption("Two lines trace this individual's ", tags$b("weight"), " (g) and ", tags$b("hind-foot length"), " (mm) at each of its captures, on separate axes; the shaded band is the middle 50% of adult weights for its species (n ≥ 8 adult weights, else no band). It plots only this one animal's handled measurements, ", tags$b("not"), " a growth curve. The points are re-encounters at irregular intervals, and a gap can be a missed detection rather than a true weight change.")),
          card(full_screen = TRUE,
            card_head("speedometer2", "Chonk Index · weight rank",
              info_pop("The Chonk Index",
                p("An ", tags$b("adult weight percentile within species"), ": i.e. \"how heavy is this animal for its kind?\""),
                p("50 = a perfectly typical adult; the delta shows how far above/below typical it sits."),
                p(tags$em("Why not a body-condition index? In these desert rodents foot length barely predicts mass, so a fancier index would just rank noise. The body-size map below shows the real relationship.")))),
            spin(plotlyOutput("chonkGauge", height = "360px")),
            chart_caption("The needle is this animal's ", tags$b("adult-weight percentile within its species"), " at this site: 50 marks a perfectly typical adult, the delta reads against that midpoint. Ranked against the pool of same-species individuals with a mean adult weight (drawn only where that pool has ≥ 4 individuals); weights flagged as possible data-entry errors (beyond ±5·MAD) are excluded before ranking (matching the species median), so one bad reading can't skew an animal's rank or its pool. It is a", tags$b("relative weight rank, not a body-condition score or a health verdict"), "; a rodent can rank heavy simply for being large-framed, so read it beside the body-size map below."))
        ),
        card(full_screen = TRUE,
             card_head("bullseye", "Body-size map · where it sits among its species",
               info_pop("Body-size map",
                 p("Every measured animal plotted by ", tags$b("weight × hind-foot length"), ". The faint grey dots are all other species; the colored cloud is ", tags$b("this animal's species"), " (by life stage)."),
                 p("The ", tags$b("gold diamonds"), " are this individual's captures: high in the cloud = a big one."),
                 p("A dashed ", tags$b("size–mass fit line"), " is drawn ", tags$em("only"), " for species where length actually predicts mass (so you're never shown a fake trend.)")),
               tags$span(class = "card-hint", style = "margin-left:auto", "this animal in gold")),
             spin(plotlyOutput("morphoPlot", height = "420px")),
             chart_caption("Each point is one measured capture placed by ", tags$b("hind-foot length × weight"), ": faint grey is every other species, the coloured cloud is this animal's species (by life stage), and gold diamonds are this individual. The dashed size–mass line is drawn ", tags$b("only"), " where the relationship is real (≥ 15 adults and |r| ≥ 0.3), so its absence means hind-foot barely predicts mass here; read the diamond's ", tags$b("position in the cloud, not a trend"), ". Paired measurements from handled animals, not a size distribution of the population.")),
        card(card_head("clock-history", "Capture history",
               info_pop("Capture history", p("Every individual capture event for this animal: date, plot, trap cell, measurements, and field notes. Use the search box to filter."))),
             spin(DT::DTOutput("capHistory")),
             chart_caption("One row per ", tags$b("capture event"), " for this animal: date, plot, trap cell, recapture flag, weight, hind foot, sex, life stage, fate, and field remarks, exactly as recorded. Blank measurement cells are fields left unrecorded at that handling, not zeros. It is this individual's ", tags$b("full handling record, not a movement track"), ": rows are trap re-encounters, so a long gap between dates is time undetected, not time absent."))
        ))
      ),

      nav_panel(
        title = tagList(bs_icon("info-circle"), " About"),
        value = "about",
        uiOutput("aboutPanel")
      )
    )
  ),

  # (The site report card is now a server-side PDF streamed by downloadHandler
  #  output$reportPdf — see the hero downloadLink — so there's no hidden HTML to
  #  print here anymore.)

  # ---- Desert Data Labs business footer ----------------------------------
  div(class = "ddl-footer",
    div(tags$a(class = "custom-cta",
      href = "mailto:desertdatalabs@gmail.com?subject=NEON%20Small%20Mammal%20Tracker",
      span(class = "hand", "\U0001F44B"), "Questions or feedback? Email Desert Data Labs.")),
    p(style = "margin-top:12px",
      HTML("Built by <strong>Desert Data Labs</strong> · Tucson, AZ · "),
      tags$a(href = "mailto:desertdatalabs@gmail.com?subject=NEON%20Small%20Mammal%20Tracker", "desertdatalabs@gmail.com")),
    suite_directory_nav(),
    footer_provenance()
  )
)
