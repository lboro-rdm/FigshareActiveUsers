library(shiny)
library(tidyverse)
library(janitor)
library(DT)
library(httr2)

# ── School mapping ────────────────────────────────────────────────────────────
assign_school <- function(group) {
  case_when(
    group %in% c(
      "Aeronautical and Automotive Engineering",
      "Chemical Engineering",
      "Materials",
      "Aeronautical, Automotive, Chemical and Materials Engineering"
    ) ~ "AACME",
    
    group %in% c(
      "Mechanical, Electrical and Manufacturing Engineering"
    ) ~ "Wolfson",
    
    group %in% c("Design", "Creative Arts") ~ "DCA",
    
    group %in% c(
      "Architecture, Building and Civil Engineering"
    ) ~ "ABCE",
    
    group %in% c(
      "Physics", "Mathematical Sciences", "Mathematics Education",
      "Computer Science", "Chemistry", "Science"
    ) ~ "Science",
    
    group %in% c(
      "Geography and Environment",
      "Criminology, Sociology and Social Policy",
      "International Relations, Politics and History",
      "Language Centre", "Communication and Media",
      "English", "Social Sciences and Humanities",
      "Loughborough Law"
    ) ~ "SSH",
    
    group == "Sport, Exercise and Health Sciences" ~ "SEHS",
    group == "Loughborough Business School"        ~ "Business School",
    group == "Loughborough University London"      ~ "Loughborough London",
    
    TRUE ~ NA_character_
  )
}

fetch_data_items <- function(author_name, page_size = 100) {
  out <- list()
  page <- 1
  repeat {
    res <- request("https://api.figshare.com/v2/articles/search") %>%
      req_body_json(list(
        search_for = paste0(':author: "', author_name, '"'),
        item_type  = 3,                 # 3 = Dataset
        page       = page,
        page_size  = page_size
      )) %>%
      req_retry(max_tries = 3) %>%
      req_perform() %>%
      resp_body_json(simplifyVector = TRUE)
    
    if (length(res) == 0) break
    out[[page]] <- as_tibble(res[, c("id", "title")])
    if (nrow(res) < page_size) break
    page <- page + 1
    Sys.sleep(0.2)
  }
  bind_rows(out)
}

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # ── Reactive: processed data ──────────────────────────────────────────────
  active_users <- reactive({
    req(input$csv)
    read.csv(input$csv$datapath) %>%
      clean_names() %>%
      filter(account_status == "active") %>%
      mutate(school = assign_school(group))
  })
  
  owned_counts <- reactive({
    req(active_users())
    user_counts <- active_users() %>%
      filter(!is.na(school)) %>%
      count(school, name = "n_users")
    
    user_counts %>%
      left_join(
        active_users() %>%
          filter(!is.na(school), public_items_owned_number_of_owned_items > 1) %>%
          count(school, name = "n_owned"),
        by = "school"
      ) %>%
      mutate(
        n_owned   = replace_na(n_owned, 0),
        pct_owned = round(n_owned / n_users * 100, 1)
      ) %>%
      arrange(desc(pct_owned))
  })
  
  school_10plus <- reactive({
    req(active_users())
    active_users() %>%
      filter(!is.na(school), public_items_owned_number_of_owned_items >= 10) %>%
      count(school, name = "n_users") %>%
      arrange(desc(n_users))
  })
  
  users_10plus <- reactive({
    req(active_users())
    active_users() %>%
      filter(!is.na(school), public_items_owned_number_of_owned_items >= 10) %>%
      mutate(
        user_id = as.character(user_id),
        profile_url = paste0(
          "https://repository.lboro.ac.uk/authors/",
          str_replace_all(str_squish(author_name), " ", "_"), "/", user_id
        ),
        author_link = paste0(
          "<a href='", profile_url, "' target='_blank' rel='noopener'>",
          htmltools::htmlEscape(author_name), "</a>"
        )
      )
  })
  
  supp_counts <- eventReactive(input$run_search, {
    users <- users_10plus()
    withProgress(message = "Searching repository...", value = 0, {
      map2_dfr(users$user_id, users$author_name, function(id, name) {
        incProgress(1 / nrow(users), detail = name)
        items <- tryCatch(fetch_data_items(str_squish(name)),
                          error = function(e) NULL)
        tibble(
          user_id     = id,
          n_data      = if (is.null(items)) NA_integer_ else nrow(items),
          n_supp_data = if (is.null(items)) NA_integer_ else
            sum(str_detect(items$title, regex("^\\s*Supplementary", ignore_case = TRUE)))
        )
      })
    })
  })
  
  users_10plus_final <- reactive({
    base <- users_10plus()
    if (input$run_search == 0) {
      base %>% mutate(n_data = NA_integer_, n_supp_data = NA_integer_)
    } else {
      left_join(base, supp_counts(), by = "user_id")
    }
  })
  
  # ── Render tabs only after upload ─────────────────────────────────────────
  output$tabs_ui <- renderUI({
    req(input$csv)
    tabsetPanel(
      tabPanel("Owned items (>1)",
               br(),
               DTOutput("tbl_owned_counts")
      ),
      tabPanel("Power users (≥10 items) — by school",
               br(),
               DTOutput("tbl_school_10plus")
      ),
      tabPanel("Power users (≥10 items) — individuals",
               br(),
               DTOutput("tbl_users_10plus")
      )
    )
  })
  
  # ── Tables ────────────────────────────────────────────────────────────────
  output$tbl_owned_counts <- renderDT({
    owned_counts() %>%
      rename(School = school, `Total users` = n_users,
             `Users with >1 item` = n_owned, `% with >1 item` = pct_owned) %>%
      datatable(rownames = FALSE, options = list(pageLength = 15))
  })
  
  output$tbl_school_10plus <- renderDT({
    school_10plus() %>%
      rename(School = school, `Users with ≥10 items` = n_users) %>%
      datatable(rownames = FALSE, options = list(pageLength = 15))
  })
  
  output$tbl_users_10plus <- renderDT({
    users_10plus_final() %>%
      mutate(
        items_excl_supp = public_items_owned_number_of_owned_items - n_supp_data
      ) %>%
      select(school, author_link, public_items_owned_number_of_owned_items,
             n_data, n_supp_data, items_excl_supp) %>%
      arrange(school, desc(n_supp_data)) %>%
      rename(School = school, Name = author_link,
             `Public items owned` = public_items_owned_number_of_owned_items,
             `Data items` = n_data,
             `Supplementary data items` = n_supp_data,
             `Public items excl. supplementary` = items_excl_supp) %>%
      datatable(rownames = FALSE, escape = FALSE, options = list(pageLength = 25))
  })
}