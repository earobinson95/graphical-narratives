library(shiny)
library(shinyjs)
library(RSQLite)
library(DBI)
library(markdown)

#db_con <- dbConnect(SQLite(), dbname = here::here("study_data.db"))

db_con <- dbConnect(
  RPostgres::Postgres(),
  host     = Sys.getenv("DB_HOST"),
  port     = as.integer(Sys.getenv("DB_PORT", "5432")),
  dbname   = Sys.getenv("DB_NAME"),
  user     = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASSWORD"),
  sslmode  = "require"
)

onStop(function() dbDisconnect(db_con))

is_answered <- function(x) {
  !is.null(x) &&
    length(x) == 1 &&
    !is.na(x) &&
    trimws(as.character(x)) != ""
}

all_answered <- function(input, ids) {
  all(vapply(ids, function(i) is_answered(input[[i]]), logical(1)))
}

or_na <- function(x) {
  if (is.null(x) || length(x) == 0) NA_character_ else as.character(x)
}

int_answers <- function(input, ids) {
  setNames(lapply(ids, function(i) as.integer(input[[i]])), ids)
}

nfc_items   <- paste0("nfc_", 1:6)
comp_items  <- paste0("comp_", 1:3)
trust_items <- paste0("tr_", 1:5)
gtd_items <- paste0("gtd_", 1:4)

demo_required <- c("prolific_id", "age", "gender", "education",
                   nfc_items, gtd_items)

nav_lock_js <- '
(function () {
  if (window.navLocked) return;
  window.navLocked = true;

  var navLinks = "#inNavBar a, .navbar-nav a, #study_subtabs a";
  var navKeys = ["Enter", " ", "ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown", "Home", "End"];

  var style = document.createElement("style");
  style.textContent = navLinks + " { pointer-events: none !important; cursor: default; opacity: 1; }";
  document.head.appendChild(style);

  function blockIfNav(e) {
    if (e.target && e.target.closest && e.target.closest(navLinks)) {
      e.preventDefault();
      e.stopImmediatePropagation();
    }
  }

  document.addEventListener("click", blockIfNav, true);
  document.addEventListener("keydown", function (e) {
    if (navKeys.indexOf(e.key) !== -1) blockIfNav(e);
  }, true);
})();
'

DEV_NAV <- FALSE

# ------ #
# Server #
# ------ #

function(input, output, session) {
  
  main_tab <- reactiveVal(NULL) 
  sub_tab  <- reactiveVal(NULL) 
  
  go_main <- function(tab) {
    main_tab(tab)
    updateTabsetPanel(session, "inNavBar", selected = tab)
  }
  
  go_sub <- function(tab) {
    sub_tab(tab)
    updateTabsetPanel(session, "study_subtabs", selected = tab)
  }
  
  if (!DEV_NAV) shinyjs::runjs(nav_lock_js)
  
  observeEvent(input$inNavBar, {
    if (DEV_NAV || is.null(main_tab())) {
      main_tab(input$inNavBar)
    } else if (!identical(input$inNavBar, main_tab())) {
      updateTabsetPanel(session, "inNavBar", selected = main_tab())
    }
  })
  
  observeEvent(input$study_subtabs, {
    if (DEV_NAV || is.null(sub_tab())) {
      sub_tab(input$study_subtabs)
    } else if (!identical(input$study_subtabs, sub_tab())) {
      updateTabsetPanel(session, "study_subtabs", selected = sub_tab())
    }
  })
  
  # ----- #
  # State #
  # ----- #
  
  condition <- reactiveVal(NULL)
  
  instructions_done   <- reactiveVal(FALSE)
  saved_notes         <- reactiveVal(NULL)
  notes_submitted     <- reactiveVal(FALSE)
  saved_takeaways     <- reactiveVal(NULL)
  takeaways_submitted <- reactiveVal(FALSE)
  submission_started  <- reactiveVal(FALSE)
  saved_comprehension <- reactiveVal(NULL)
  comprehension_submitted <- reactiveVal(FALSE)
  
  # -------- #
  # Dev only #
  # -------- #
  
  if (DEV_NAV) {
    condition("reader_driven")   # or "author_driven"
    instructions_done(TRUE)
    
    # floating menu for the hidden study subtabs
    insertUI(
      selector = "body",
      where    = "beforeEnd",
      ui = tags$div(
        style = "position:fixed; bottom:10px; right:10px; z-index:2000;
                 background:#fff; border:2px dashed #F58518; padding:10px;",
        radioButtons(
          "dev_subtab",
          "Study subtab (dev)",
          choices = c(
            "Instructions"  = "instruction-tab",
            "Explore"       = "explore-tab",
            "Takeaways"     = "takeaways-tab",
            "Comprehension" = "comprehension-tab",
            "Trust"         = "trust-tab"
          )
        )
      )
    )
    
    observeEvent(input$dev_subtab, {
      go_main("study-tab")
      go_sub(input$dev_subtab)
    }, ignoreInit = TRUE)
    
    # keep the menu in step with the Next buttons
    observeEvent(sub_tab(), {
      updateRadioButtons(session, "dev_subtab", selected = sub_tab())
    })
  }
  
  # ---------------- #
  # Informed Consent #
  # ---------------- #
  
  observe({
    shinyjs::toggleState("begin_exp", isTRUE(input$consent))
  })
  
  observeEvent(input$begin_exp, {
    if (isTRUE(input$consent)) {
      if (is.null(condition())) {
        condition(sample(c("author_driven", "reader_driven"), 1))
      }
      
      go_main("demographics-tab")
    } else {
      showNotification("Please provide informed consent.", type = "warning")
    }
  })
  
  # ------------ #
  # Demographics #
  # ------------ #
  
  observe({
    shinyjs::toggleState("submit_demo", all_answered(input, demo_required))
  })
  
  observeEvent(input$submit_demo, {
    required <- c("prolific_id", "age", "gender", "education", nfc_items, gtd_items)
    
    unanswered <- !vapply(
      required,
      function(i) is_answered(input[[i]]),
      logical(1)
    )
    
    if (any(unanswered)) {
      showNotification(
        paste0("Please answer all questions (", sum(unanswered), " remaining)."),
        type = "warning"
      )
      return()
    }
    
    demographics <- data.frame(
      session_id  = session$token,
      condition   = condition(),
      prolific_id = trimws(input$prolific_id),
      age         = input$age,
      gender      = input$gender,
      education   = input$education,
      int_answers(input, nfc_items),
      int_answers(input, gtd_items),
      submitted_at = as.character(Sys.time()),
      stringsAsFactors = FALSE
    )
    
    dbWriteTable(
      db_con,
      "demographics",
      demographics,
      append = TRUE,
      row.names = FALSE
    )
    
    go_main("study-tab")
    go_sub("instruction-tab")
  })
  
  # ------------ #
  # Instructions #
  # ------------ #
  
  output$instructions <- renderUI({
    req(condition())
    
    src <- switch(
      condition(),
      author_driven = "instructions_author.md",
      reader_driven = "instructions_reader.md"
    )
    
    includeMarkdown(file.path("www", src))
  })
  
  # --------- #
  # Narrative #
  # --------- #
  
  output$narrative <- renderUI({
    req(condition(), instructions_done())
    
    src <- switch(
      condition(),
      author_driven = "bushfires_author.html",
      reader_driven = "bushfires_reader.html"
    )
    
    tags$iframe(
      id    = "study_iframe",
      src   = src,
      style = "width:100%; height:80vh; border:none;",
      # set the section once the page has loaded
      onload = "var t = this.contentWindow.Tracker;
                if (t && t.setSection) t.setSection('explore');"
    )
  })
  
  observeEvent(sub_tab(), {
    section <- sub("-tab$", "", sub_tab())
    
    shinyjs::runjs(sprintf("
      var f = document.getElementById('study_iframe');

      if (f && f.contentWindow && f.contentWindow.Tracker &&
          f.contentWindow.Tracker.setSection) {
        f.contentWindow.Tracker.setSection('%s');
      }
    ", section))
  })
  
  # ----- #
  # Study #
  # ----- #
  
  output$tasks <- renderUI({
    current_tab <- sub_tab()
    
    req(current_tab)
    
    if (current_tab == "explore-tab") {
      
      tagList(
        h4("Notes"),
        
        textAreaInput(
          "participant_notes",
          label       = NULL,
          placeholder = "Type here",
          width       = "100%",
          height      = "500px",
          resize      = "vertical"
        ),
        
        actionButton("next_notes", "Next", class = "btn btn-info")
      )
      
    } else if (current_tab == "takeaways-tab") {
      
      tagList(
        h4("Notes"),
        wellPanel(textOutput("saved_notes_display")),
        
        hr(),
        
        h4("Your Takeaways"),
        
        textAreaInput(
          "takeaway1",
          label       = NULL,
          placeholder = "Takeaway #1",
          width       = "100%",
          height      = "100px",
          resize      = "vertical"
        ),
        
        textAreaInput(
          "takeaway2",
          label       = NULL,
          placeholder = "Takeaway #2",
          width       = "100%",
          height      = "100px",
          resize      = "vertical"
        ),
        
        textAreaInput(
          "takeaway3",
          label       = NULL,
          placeholder = "Takeaway #3",
          width       = "100%",
          height      = "100px",
          resize      = "vertical"
        ),
        
        shinyjs::disabled(
          actionButton("next_takeaways", "Next", class = "btn btn-info")
        )
      )
      
    } else if (current_tab == "comprehension-tab") {
      
      tagList(
        h4("Notes"),
        wellPanel(textOutput("saved_notes_display")),
        
        hr(),
        
        h4("Comprehension"),
        
        radioButtons(
          inputId  = "comp_1",
          label    = "Which month had the greatest number of bushfires in forests?",
          choices  = c("December 2019", "January 2020", "February 2020", "March 2020"),
          selected = character(0)
        ),
        
        numericInput(
          inputId = "comp_2",
          label   = "Overall, how many more bushfires were caused by lightning than by accident?",
          value   = NA,
          min     = 0,
          step    = 1,
          width   = "100%"
        ),
        
        radioButtons(
          inputId  = "comp_3",
          label    = "If a new bushfire were reported to have ignited in a non-forest area in March 2020, what would be its most likely cause based on the graphs?",
          choices  = c("Accident", "Arson", "Burning Off", "Lightning"),
          selected = character(0)
        ),
        
        shinyjs::disabled(
          actionButton("next_comprehension", "Next", class = "btn btn-info")
        )
      )
    }
  })
  
  output$saved_notes_display <- renderText({
    saved_notes()
  })
  
  # Instructions
  
  observeEvent(input$next_instructions, {
    instructions_done(TRUE)
    go_sub("explore-tab")
  })
  
  # Explore
  
  observeEvent(input$next_notes, {
    saved_notes(input$participant_notes)
    notes_submitted(TRUE)
    go_sub("takeaways-tab")
  })
  
  # Takeaways
  
  takeaway_ids <- c("takeaway1", "takeaway2", "takeaway3")
  
  observe({
    req(sub_tab() == "takeaways-tab")
    shinyjs::toggleState("next_takeaways", all_answered(input, takeaway_ids))
  })
  
  observeEvent(input$next_takeaways, {
    if (!isTRUE(notes_submitted())) {
      return()
    }
    
    if (!all_answered(input, takeaway_ids)) {
      showNotification("Please complete all three takeaways.", type = "warning")
      return()
    }
    
    saved_takeaways(list(
      takeaway1 = input$takeaway1,
      takeaway2 = input$takeaway2,
      takeaway3 = input$takeaway3
    ))
    takeaways_submitted(TRUE)
    
    go_sub("comprehension-tab")
  })
  
  # Comprehension
  
  observe({
    req(sub_tab() == "comprehension-tab")
    
    shinyjs::toggleState("next_comprehension", all_answered(input, comp_items))
  })
  
  observeEvent(input$next_comprehension, {
    if (!isTRUE(takeaways_submitted())) {
      return()
    }
    
    if (!all_answered(input, comp_items)) {
      showNotification(
        "Please answer all comprehension questions.",
        type = "warning"
      )
      return()
    }
    
    saved_comprehension(list(
      comp_1 = input$comp_1,
      comp_2 = input$comp_2,
      comp_3 = input$comp_3
    ))
    comprehension_submitted(TRUE)
    
    go_sub("trust-tab")
  })
  
  # Trust
  
  observe({
    req(sub_tab() == "trust-tab")
    shinyjs::toggleState("finish_exp", all_answered(input, trust_items))
  })
  
  observeEvent(input$finish_exp, {
    
    # prevent duplicate submissions
    if (isTRUE(submission_started())) {
      return()
    }
    
    if (!isTRUE(notes_submitted()) ||
        !isTRUE(takeaways_submitted()) ||
        !isTRUE(comprehension_submitted())) {
      showNotification(
        "Please complete the previous sections first.",
        type = "warning"
      )
      return()
    }
    
    if (!all_answered(input, trust_items)) {
      showNotification("Please answer all trust questions.", type = "warning")
      return()
    }
    
    submission_started(TRUE)
    shinyjs::disable("finish_exp")
    
    takeaways     <- saved_takeaways()
    comprehension <- saved_comprehension()
    
    responses <- data.frame(
      session_id   = session$token,
      condition    = condition(),
      notes        = or_na(saved_notes()),
      takeaway_1   = or_na(takeaways$takeaway1),
      takeaway_2   = or_na(takeaways$takeaway2),
      takeaway_3   = or_na(takeaways$takeaway3),
      comp_1       = or_na(comprehension$comp_1),
      comp_2       = as.numeric(comprehension$comp_2),
      comp_3       = or_na(comprehension$comp_3),
      int_answers(input, trust_items),
      submitted_at = as.character(Sys.time()),
      stringsAsFactors = FALSE
    )
    
    tryCatch(
      dbWriteTable(
        db_con,
        "responses",
        responses,
        append = TRUE,
        row.names = FALSE
      ),
      error = function(e) {
        message("responses write failed: ", conditionMessage(e))
      }
    )
    
    shinyjs::runjs("
      var f = document.getElementById('study_iframe');

      if (!f) {
        Shiny.setInputValue('tracker_missing', 'no iframe');
      } else if (!f.contentWindow.Tracker) {
        Shiny.setInputValue('tracker_missing', 'no Tracker in iframe');
      } else {
        f.contentWindow.Tracker.flush(true);
      }
    ")
  })
  
  # -------- #
  # Tracking #
  # -------- #
  
  observeEvent(input$tracker_missing, {
    showNotification(
      paste("Tracker problem:", input$tracker_missing),
      type = "warning"
    )
    
    go_main("done-tab")
  })
  
  observeEvent(input$tracking, {
    msg <- jsonlite::fromJSON(input$tracking, simplifyVector = FALSE)
    
    # pull one field from a list of events (NA if missing)
    num <- function(l, k) {
      vapply(
        l,
        function(e) if (is.null(e[[k]])) NA_real_ else as.numeric(e[[k]]),
        numeric(1)
      )
    }
    
    chr <- function(l, k) {
      vapply(
        l,
        function(e) if (is.null(e[[k]])) NA_character_ else as.character(e[[k]]),
        character(1)
      )
    }
    
    box <- function(l, k, i) {
      vapply(
        l,
        function(e) {
          if (is.null(e[[k]]) || length(e[[k]]) < i) {
            NA_real_
          } else {
            as.numeric(e[[k]][[i]])
          }
        },
        numeric(1)
      )
    }
    
    # scrolling
    
    scroll <- Filter(
      function(e) e$type %in% c("scroll", "view"),
      msg$events
    )
    
    if (length(scroll) > 0) {
      scroll_df <- data.frame(
        session_id = session$token,
        condition  = condition(),
        seq        = msg$seq,
        section    = chr(scroll, "section"),
        type       = chr(scroll, "type"),
        t_ms       = num(scroll, "t"),
        y          = num(scroll, "y"),
        depth      = num(scroll, "depth"),
        scroller   = chr(scroll, "scroller"),
        plot_id    = chr(scroll, "plot"),
        text_id    = chr(scroll, "text"),
        dwell_ms   = num(scroll, "dwellMs"),
        at_end     = num(scroll, "atEnd"),
        stringsAsFactors = FALSE
      )
      
      # a failed write is logged but never blocks the participant
      tryCatch(
        dbWriteTable(
          db_con,
          "scroll_events",
          scroll_df,
          append = TRUE,
          row.names = FALSE
        ),
        error = function(e) {
          message("scroll_events write failed: ", conditionMessage(e))
        }
      )
    }
    
    # clicks
    
    clicks <- Filter(function(e) e$type == "click", msg$events)
    
    if (length(clicks) > 0) {
      click_df <- data.frame(
        session_id = session$token,
        condition  = condition(),
        seq        = msg$seq,
        section    = chr(clicks, "section"),
        t_ms       = num(clicks, "t"),
        dur_ms     = num(clicks, "durMs"),
        kind       = chr(clicks, "kind"),
        plot       = chr(clicks, "plot"),
        elements   = chr(clicks, "elements"),
        labels     = chr(clicks, "labels"),
        n_elements = num(clicks, "nElements"),
        n_selected = num(clicks, "nSelected"),
        box_x0     = box(clicks, "box", 1),
        box_y0     = box(clicks, "box", 2),
        box_x1     = box(clicks, "box", 3),
        box_y1     = box(clicks, "box", 4),
        stringsAsFactors = FALSE
      )
      
      tryCatch(
        dbWriteTable(
          db_con,
          "click_events",
          click_df,
          append = TRUE,
          row.names = FALSE
        ),
        error = function(e) {
          message("click_events write failed: ", conditionMessage(e))
        }
      )
    }
    
    if (isTRUE(msg$final)) {
      go_main("done-tab")
    }
  })
}