# ==============================================================================
# SECOND REVIEW MODULE
# R/modules/mod_second_review.R
# ==============================================================================
#
# Displays second review interface for secondary reviewers
# Shows the period's resident self-ratings and coach ratings side by side
# (overlaid spider + table). The second reviewer can type over any coach
# rating; changed values are written to the coach's milestone_entry instance
# for the period, and the coach's original values are logged in
# second_miles_comment. Any change flips "agree" to No.
#
# ==============================================================================

# ---- Milestone comparison helpers -------------------------------------------
# Built straight from the period's milestone_selfevaluation_c33c (rep_<x>_self)
# and milestone_entry (rep_<x>) rows rather than gmed's overview dashboard:
# that helper filters on the raw numeric period code, but this app's pipeline
# has already translated the period to its label, so it returned nothing and
# the second reviewer saw blank plots (same workaround as mod_milestones.R P7).

SR_MILESTONE_CODES <- c("pc1", "pc2", "pc3", "pc4", "pc5", "pc6",
                        "mk1", "mk2", "mk3",
                        "sbp1", "sbp2", "sbp3",
                        "pbl1", "pbl2",            # REDCap fields use "pbl", not "pbli"
                        "prof1", "prof2", "prof3", "prof4",
                        "ics1", "ics2", "ics3")

# Titles match gmed's get_milestone_label() (IM Milestones 2.0), which isn't
# exported; keep the two in sync.
SR_MILESTONE_LABELS <- c(
  pc1 = "PC1: History",
  pc2 = "PC2: Physical Examination",
  pc3 = "PC3: Clinical Reasoning",
  pc4 = "PC4: Patient Management - Inpatient",
  pc5 = "PC5: Patient Management - Outpatient",
  pc6 = "PC6: Digital Health",
  mk1 = "MK1: Applied Foundational Sciences",
  mk2 = "MK2: Therapeutic Knowledge",
  mk3 = "MK3: Knowledge of Diagnostic Testing",
  sbp1 = "SBP1: Patient Safety and Quality Improvement",
  sbp2 = "SBP2: System Navigation for Patient-Centered Care",
  sbp3 = "SBP3: Physician Role in Health Care Systems",
  pbl1 = "PBLI1: Evidence-Based and Informed Practice",
  pbl2 = "PBLI2: Reflective Practice and Commitment to Personal Growth",
  prof1 = "PROF1: Professional Behavior",
  prof2 = "PROF2: Ethical Principles",
  prof3 = "PROF3: Accountability/Conscientiousness",
  prof4 = "PROF4: Knowledge of Systemic and Individual Factors of Well-Being",
  ics1 = "ICS1: Patient- and Family-Centered Communication",
  ics2 = "ICS2: Interprofessional and Team Communication",
  ics3 = "ICS3: Communication within Health Care Systems"
)

# Short axis label: "pbl1" -> "PBLI1"
sr_short_code <- function(code) toupper(sub("^pbl", "pbli", code))

# Pull one numeric rating per milestone code from a one-row form data frame.
# suffix = "_self" for the self-evaluation, "" for the coach's milestone_entry.
sr_extract_ratings <- function(df, suffix = "") {
  out <- stats::setNames(rep(NA_real_, length(SR_MILESTONE_CODES)), SR_MILESTONE_CODES)
  if (is.null(df) || nrow(df) == 0) return(out)
  for (code in SR_MILESTONE_CODES) {
    fld <- paste0("rep_", code, suffix)
    if (fld %in% names(df)) {
      v <- suppressWarnings(as.numeric(as.character(df[[fld]][1])))
      if (length(v) == 1 && !is.na(v)) out[[code]] <- v
    }
  }
  out
}

# Program median of coach (milestone_entry) ratings for one period, from
# rdm_data$historical_medians: the cached medians in Phase 1, the freshly
# computed ones after Phase 2. Both keep prog_mile_period as the raw REDCap
# code, so match on that (local 0 = REDCap 7) and fall back to gmed's
# period_name label. Returns all-NA when the medians are unavailable.
sr_period_medians <- function(hist_medians, period_num) {
  empty <- sr_extract_ratings(NULL)
  m <- tryCatch(hist_medians[["milestone_entry"]]$medians, error = function(e) NULL)
  if (is.null(m) || !is.data.frame(m) || nrow(m) == 0) return(empty)
  pn <- suppressWarnings(as.integer(period_num))
  if (length(pn) != 1 || is.na(pn)) return(empty)
  code <- if (identical(pn, 0L)) 7L else pn
  label <- if (code == 7L) "Intern Intro" else unname(get_period_name(pn))
  hit <- rep(FALSE, nrow(m))
  if ("prog_mile_period" %in% names(m))
    hit <- as.character(m$prog_mile_period) %in% c(as.character(code), label)
  if (!any(hit) && "period_name" %in% names(m))
    hit <- as.character(m$period_name) %in% label
  if (!any(hit)) return(empty)
  sr_extract_ratings(as.data.frame(m[which(hit)[1], , drop = FALSE]), "")
}

# Overlaid spider: resident self (dashed), program median (dotted), coach
# (filled), second-reviewer adjusted (solid, only when something was changed).
sr_milestone_spider <- function(self, coach, adjusted = NULL, median = NULL) {
  if (all(is.na(self)) && all(is.na(coach))) {
    return(plotly::plotly_empty() %>%
             plotly::add_annotations(text = "No milestone ratings for this period yet",
                                     x = 0.5, y = 0.5, showarrow = FALSE,
                                     font = list(size = 15, color = "gray")))
  }
  cl <- roundsui::roundsui_colors()
  codes <- sr_short_code(SR_MILESTONE_CODES)
  close <- function(x) c(x, x[1])
  p <- plotly::plot_ly(type = "scatterpolar")
  if (any(!is.na(self)))
    p <- p %>% plotly::add_trace(
      r = close(unname(self)), theta = close(codes), mode = "lines+markers",
      name = "Resident self-rating",
      line = list(color = cl$ink_muted, width = 2, dash = "dash"),
      marker = list(size = 6, color = cl$ink_muted))
  if (!is.null(median) && any(!is.na(median)))
    p <- p %>% plotly::add_trace(
      r = close(unname(median)), theta = close(codes), mode = "lines+markers",
      name = "Program median",
      line = list(color = cl$warning, width = 2, dash = "dot"),
      marker = list(size = 5, color = cl$warning))
  if (any(!is.na(coach)))
    p <- p %>% plotly::add_trace(
      r = close(unname(coach)), theta = close(codes), mode = "lines+markers", fill = "toself",
      name = "Coach rating",
      fillcolor = plotly::toRGB(cl$accent, 0.2),
      line = list(color = cl$accent, width = 2),
      marker = list(size = 7, color = cl$accent))
  if (!is.null(adjusted) && any(!is.na(adjusted)) && !isTRUE(all.equal(adjusted, coach)))
    p <- p %>% plotly::add_trace(
      r = close(unname(adjusted)), theta = close(codes), mode = "lines+markers",
      name = "Second reviewer",
      line = list(color = "#C0392B", width = 2.5),
      marker = list(size = 8, color = "#C0392B", symbol = "diamond"))
  p %>%
    plotly::layout(
      polar = list(radialaxis = list(visible = TRUE, range = c(0, 9), dtick = 1)),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.08),
      margin = list(t = 30, b = 30, l = 40, r = 40)
    ) %>%
    roundsui::roundsui_plotly_layout()
}

#' Second Review Module UI
#'
#' @param id Module namespace ID
#' @return UI elements for second review
#' @export
mod_second_review_ui <- function(id) {
  ns <- NS(id)

  tagList(
    # Header with resident info and navigation buttons
    fluidRow(
      column(
        width = 12,
        div(
          style = "margin-bottom: 20px; display: flex; justify-content: space-between; align-items: center;",

          # Left side: Navigation buttons
          div(
            style = "display: flex; gap: 10px;",
            actionButton(
              ns("back_to_table"),
              "\u2190 Back to Residents",
              class = "btn-secondary",
              icon = icon("table")
            )
          ),

          # Right side: Resident info header
          div(
            style = "font-size: 16px; font-weight: bold;",
            uiOutput(ns("resident_header"))
          )
        )
      )
    ),

    hr(),

    # Main content
    div(
      style = "max-width: 1400px; margin: 0 auto;",

      # Section 1: Milestone Comparison
      div(
        class = "card mb-4",
        div(
          class = "card-header",
          h4(class = "mb-0", icon("chart-line"), " Milestone Assessment Review")
        ),
        div(
          class = "card-body",
          p(class = "mb-4",
            "Compare the resident's self-assessment with the primary coach's ratings for this period. ",
            "If you disagree with a coach rating, type your rating (1-9) in the ",
            tags$strong("Second Reviewer"), " column; leave it as is to agree."
          ),

          fluidRow(
            # Overlaid spider: self vs coach (vs second-reviewer adjustments)
            column(
              width = 6,
              plotly::plotlyOutput(ns("milestone_spider"), height = "520px")
            ),
            # Side-by-side table with editable second-reviewer column
            column(
              width = 6,
              uiOutput(ns("milestone_compare_table"))
            )
          ),
          uiOutput(ns("milestone_change_note"))
        )
      ),

      # Section 2: ILP goals (resident's selections + coach's notes) and the
      # coach's finalized ILP
      div(
        class = "card mb-4",
        div(
          class = "card-header",
          h4(class = "mb-0", icon("clipboard"), " ILP Goals & Coach Plan")
        ),
        div(
          class = "card-body",
          uiOutput(ns("coach_ilp_display"))
        )
      ),

      # Section 3: Plus / Delta feedback from faculty assessments
      div(
        class = "card mb-4",
        div(
          class = "card-header",
          h4(class = "mb-0", icon("comments"), " Plus / Delta Feedback")
        ),
        div(
          class = "card-body",
          p(class = "text-muted", style = "font-size: 14px;",
            "Faculty plus/delta comments for this resident. Click an evaluation to see the full feedback."),
          gmed::mod_plus_delta_table_ui(ns("plus_delta"), title = NULL)
        )
      ),

      # Section 4: Second Reviewer Entry
      div(
        class = "card mb-4",
        div(
          class = "card-header",
          h4(class = "mb-0", icon("check-square"), " Second Reviewer Assessment")
        ),
        div(
          class = "card-body",

          # Approval question
          div(
            class = "mb-3",
            tags$label(
              class = "fw-bold",
              "Do you agree with the milestones as reported by the primary coach?"
            ),
            div(
              style = "margin-top: 10px;",
              # Rendered server-side so a saved answer is pre-selected
              uiOutput(ns("second_approve_slot"))
            )
          ),

          hr(),

          # Conditional milestone comments (only show if disagree)
          uiOutput(ns("milestone_comments_section")),

          # General comments
          div(
            class = "mb-3",
            tags$label(
              class = "fw-bold",
              "Comments on ILP or anything else:"
            ),
            coach_note_ui(ns, "second_comments")
          )
        )
      )
    ),

    hr(),

    # Submit button at bottom
    fluidRow(
      column(
        width = 12,
        style = "margin-top: 20px; margin-bottom: 20px;",
        div(
          style = "text-align: center;",
          actionButton(
            ns("submit_second_review"),
            "Submit Second Review",
            class = "btn-primary btn-lg",
            style = "padding: 10px 30px;",
            icon = icon("check-circle")
          ),
          br(),
          br(),
          p(
            style = "color: var(--roundsui-ink-muted); font-size: 14px;",
            "Complete all required fields before submitting"
          )
        )
      )
    )
  )
}

#' Second Review Module Server
#'
#' @param id Module namespace ID
#' @param selected_resident Reactive containing selected resident info
#' @param rdm_data Reactive containing all RDM data
#' @param current_period Reactive containing current period number
#' @export
mod_second_review_server <- function(id, selected_resident, rdm_data, current_period) {
  moduleServer(id, function(input, output, session) {

    # Reactive to get resident data
    resident_data <- reactive({
      req(selected_resident())
      req(rdm_data())
      req(current_period())

      # Extract values from reactives
      resident_id <- selected_resident()$record_id
      period_number <- current_period()
      data <- rdm_data()

      # Call helper function with actual values
      get_resident_period_data(
        rdm_data = data,
        record_id = resident_id,
        current_period = period_number,
        include_previous = FALSE
      )
    })

    # Display resident header
    output$resident_header <- renderUI({
      req(resident_data())
      req(current_period())

      res_data <- resident_data()$resident_info
      period_num <- current_period()

      HTML(sprintf(
        "<span style='color: var(--roundsui-ink);'>Second Review: %s</span> | <span style='color: var(--roundsui-ink-muted);'>%s | Period: %s</span>",
        res_data$full_name,
        res_data$Level,
        PERIOD_NAMES[period_num + 1]
      ))
    })

    # ---- Milestone data for this period ------------------------------------
    self_ratings <- reactive({
      req(resident_data())
      sr_extract_ratings(resident_data()$current_period$milestone_selfevaluation, "_self")
    })

    coach_entry_row <- reactive({
      req(resident_data())
      df <- resident_data()$current_period$milestone_entry
      if (is.null(df) || nrow(df) == 0) NULL else df[1, , drop = FALSE]
    })

    coach_ratings <- reactive({
      sr_extract_ratings(coach_entry_row(), "")
    })

    # Program median of coach ratings for this period (all-NA if unavailable)
    median_ratings <- reactive({
      req(rdm_data(), current_period())
      sr_period_medians(rdm_data()$historical_medians, current_period())
    })

    # Second reviewer's numbers: the typed value where valid, otherwise the
    # coach's value (so an untouched row counts as agreement).
    adjusted_ratings <- reactive({
      coach <- coach_ratings()
      out <- coach
      for (code in SR_MILESTONE_CODES) {
        v <- input[[paste0("adj_", code)]]
        if (!is.null(v) && length(v) == 1 && !is.na(v) &&
            v >= 1 && v <= 9 && v == round(v)) out[[code]] <- as.numeric(v)
      }
      out
    })

    # Rows where the second reviewer's number differs from the coach's
    milestone_changes <- reactive({
      coach <- coach_ratings()
      adj <- adjusted_ratings()
      changed <- SR_MILESTONE_CODES[!is.na(adj) & (is.na(coach) | adj != coach)]
      if (length(changed) == 0) return(NULL)
      data.frame(code = changed,
                 coach = unname(coach[changed]),
                 second = unname(adj[changed]),
                 stringsAsFactors = FALSE)
    })

    invalid_entries <- reactive({
      bad <- character(0)
      for (code in SR_MILESTONE_CODES) {
        v <- input[[paste0("adj_", code)]]
        if (!is.null(v) && length(v) == 1 && !is.na(v) &&
            (v < 1 || v > 9 || v != round(v))) bad <- c(bad, sr_short_code(code))
      }
      bad
    })

    output$milestone_spider <- plotly::renderPlotly({
      sr_milestone_spider(self_ratings(), coach_ratings(), adjusted_ratings(),
                          median = median_ratings())
    })

    output$milestone_compare_table <- renderUI({
      self <- self_ratings()
      coach <- coach_ratings()
      med <- median_ratings()
      has_coach <- any(!is.na(coach))
      fmt <- function(x) if (is.na(x)) "—" else format(round(x, 1))

      tagList(
        if (!has_coach) div(
          class = "alert alert-warning",
          icon("exclamation-triangle"),
          " The primary coach hasn't entered milestone ratings for this period yet, so there is nothing to adjust."
        ),
        tags$table(
          class = "table table-sm table-striped table-bordered",
          style = "background-color: var(--roundsui-surface); font-size: 0.9rem;",
          tags$thead(tags$tr(
            tags$th("Milestone"),
            tags$th(style = "text-align:center; width: 70px;", "Self"),
            tags$th(style = "text-align:center; width: 70px;", "Coach"),
            tags$th(style = "text-align:center; width: 70px;",
                    title = "Program median of coach ratings for this period",
                    "Median"),
            tags$th(style = "text-align:center; width: 100px;", "Second Reviewer")
          )),
          tags$tbody(lapply(SR_MILESTONE_CODES, function(code) {
            tags$tr(
              tags$td(style = "vertical-align: middle;",
                      tags$span(title = SR_MILESTONE_LABELS[[code]],
                                SR_MILESTONE_LABELS[[code]])),
              tags$td(style = "text-align:center; vertical-align: middle;", fmt(self[[code]])),
              tags$td(style = "text-align:center; vertical-align: middle; font-weight: 600;",
                      fmt(coach[[code]])),
              tags$td(style = "text-align:center; vertical-align: middle; color: var(--roundsui-ink-muted);",
                      fmt(med[[code]])),
              tags$td(
                style = "vertical-align: middle;",
                if (has_coach) numericInput(
                  session$ns(paste0("adj_", code)), label = NULL,
                  value = if (is.na(coach[[code]])) NA else coach[[code]],
                  min = 1, max = 9, step = 1, width = "80px"
                ) else "—"
              )
            )
          }))
        )
      )
    })

    output$milestone_change_note <- renderUI({
      bad <- invalid_entries()
      ch <- milestone_changes()
      tagList(
        if (length(bad) > 0) div(
          class = "alert alert-danger mt-2",
          icon("times-circle"),
          sprintf(" Ratings must be whole numbers from 1 to 9: %s", paste(bad, collapse = ", "))
        ),
        if (!is.null(ch)) div(
          class = "alert alert-info mt-2",
          icon("pen"),
          sprintf(" You changed %d milestone%s: %s. On submit these replace the coach's ratings for this period, and the original values are recorded in your milestone comments.",
                  nrow(ch), if (nrow(ch) == 1) "" else "s",
                  paste(sprintf("%s %s → %s", sr_short_code(ch$code),
                                ifelse(is.na(ch$coach), "—", as.character(ch$coach)),
                                as.character(ch$second)), collapse = "; "))
        )
      )
    })

    # Changing any number means not agreeing as reported — flip the
    # approval radio to "No" so the comment box opens.
    observeEvent(milestone_changes(), {
      if (!is.null(milestone_changes()) && !identical(input$second_approve, "0")) {
        updateRadioButtons(session, "second_approve", selected = "0")
      }
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # ILP goals for this period (the resident's milestone + target level +
    # plan from the ilp form, with the coach's per-goal note from coach_rev),
    # then the coach's finalized ILP (coach_ilp_final). Goal parsing reuses
    # coach_ilp_goals() from mod_goals.R, same as the coach's ILP section.
    output$coach_ilp_display <- renderUI({
      req(resident_data())
      cp <- resident_data()$current_period
      coach_rev <- cp$coach_rev
      faint <- function(txt) tags$em(style = "color: var(--roundsui-ink-faint);", txt)
      kicker <- "font-size:0.78rem; font-weight:700; text-transform:uppercase; letter-spacing:.04em; color: var(--roundsui-ink-muted);"

      goals <- coach_ilp_goals(cp$ilp)
      has_goals <- any(vapply(goals, function(x) nzchar(x$goal), logical(1)))
      goal_notes <- vapply(.COACH_GOAL_FIELDS, function(f) ctx_val(coach_rev, f), character(1))
      general_note <- ctx_val(coach_rev, "coach_mile_goal")
      final_ilp <- ctx_val(coach_rev, "coach_ilp_final")

      goals_ui <- if (!has_goals) {
        p(faint("No ILP goals on file for this period."))
      } else {
        tagList(lapply(goals, function(x) {
          note <- goal_notes[[x$domain]]
          div(class = "mb-3 pb-2", style = "border-bottom: 1px solid var(--roundsui-border);",
            div(style = kicker, x$domain_label),
            if (nzchar(x$goal))
              div(style = "font-weight:700; margin:2px 0;",
                  x$goal, if (nzchar(x$level)) paste0(" \u00b7 target level ", x$level))
            else div(faint("No goal set.")),
            if (nzchar(x$how))
              div(style = "font-size:0.9rem; white-space:pre-wrap;",
                  tags$span(class = "text-muted", "Resident's plan: "), x$how),
            div(style = "font-size:0.9rem; white-space:pre-wrap; margin-top:2px;",
                tags$span(class = "text-muted", "Coach's note: "),
                if (nzchar(note)) note else faint("none")))
        }))
      }

      # Older reviews (before per-goal notes, Nov 2026) and Intern Intro only
      # have the one combined note. Show it when there are no per-goal notes.
      general_ui <- if (!any(nzchar(goal_notes)) && nzchar(general_note))
        div(class = "mb-3",
            div(style = kicker, "Coach's notes on goals"),
            p(style = "white-space: pre-wrap; margin:2px 0;", general_note))

      final_ui <- div(
        class = "mt-3",
        div(style = kicker, "Coach's finalized ILP"),
        if (is.null(coach_rev) || nrow(coach_rev) == 0)
          p(faint("No coach review available for this period"))
        else if (!nzchar(final_ilp))
          p(faint("Coach has not entered the finalized ILP yet"))
        else div(
          class = "well",
          style = "background-color: var(--roundsui-surface-2); padding: 15px; border: 1px solid var(--roundsui-border); margin-top: 4px;",
          p(style = "white-space: pre-wrap; margin-bottom: 0;", final_ilp)
        )
      )

      tagList(goals_ui, general_ui, final_ui)
    })

    # Inputs pre-filled from a saved second_review for this period, so
    # reopening a review shows what was entered
    output$second_approve_slot <- renderUI({
      saved <- coach_note_saved_value(resident_data(), "second_approve", "second_review")
      radioButtons(
        session$ns("second_approve"),
        label = NULL,
        choices = c("Yes" = "1", "No" = "0"),
        selected = if (saved %in% c("1", "0")) saved else character(0),
        inline = TRUE
      )
    })

    coach_note_server(
      output, session, "second_comments", resident_data,
      form = "second_review",
      rows = 6,
      placeholder = "Enter your comments on the ILP, goals, or any other aspects of the review..."
    )

    # Conditional milestone comments section
    output$milestone_comments_section <- renderUI({
      req(input$second_approve)

      if (input$second_approve == "0") {  # If "No" selected
        div(
          class = "mb-3",
          div(
            class = "alert alert-warning",
            icon("exclamation-triangle"),
            " You indicated disagreement with the milestone ratings. Please explain your concerns below."
          ),
          tags$label(
            class = "fw-bold",
            "Comments on changes to Milestones:"
          ),
          textAreaInput(
            session$ns("second_miles_comment"),
            label = NULL,
            value = coach_note_saved_value(
              resident_data(), "second_miles_comment", "second_review"
            ),
            rows = 6,
            placeholder = "Explain which milestones you disagree with and why..."
          ),
          tags$hr()
        )
      } else {
        NULL
      }
    })

    # Plus/delta table: full assessment data, filtered by record_id inside
    # the gmed module (same source as the coach Evaluations section).
    plus_delta_data <- reactive({
      req(rdm_data())
      forms <- rdm_data()$all_forms
      if (!is.null(forms) && "assessment" %in% names(forms)) forms$assessment else data.frame()
    })
    plus_delta_record_id <- reactive({
      req(selected_resident())
      selected_resident()$record_id
    })
    gmed::mod_plus_delta_table_server(
      "plus_delta",
      rdm_data = plus_delta_data,
      record_id = plus_delta_record_id
    )

    # Fired by the success modal's "Return to Resident Table" button; the
    # parent app navigates back and refreshes data so the check mark shows.
    post_submit_return_rv <- reactiveVal(0)
    observeEvent(input$return_to_table, {
      removeModal()
      post_submit_return_rv(post_submit_return_rv() + 1)
    })

    # Back to table button
    back_to_table_clicked <- reactive({
      input$back_to_table
    })

    observeEvent(input$back_to_table, {
      showNotification(
        "Returning to resident table",
        type = "message",
        duration = 2
      )
    })

    # Handle submission
    observeEvent(input$submit_second_review, {
      req(resident_data())
      req(current_period())

      # Validate required fields
      if (is.null(input$second_approve) || input$second_approve == "") {
        showNotification(
          "Please indicate whether you agree with the milestone ratings",
          type = "warning",
          duration = 5
        )
        return()
      }

      if (length(invalid_entries()) > 0) {
        showNotification(
          paste("Milestone ratings must be whole numbers from 1 to 9:",
                paste(invalid_entries(), collapse = ", ")),
          type = "warning", duration = 6
        )
        return()
      }

      changes <- milestone_changes()

      # If disagree, require milestone comments
      if (input$second_approve == "0") {
        if (is.null(input$second_miles_comment) || trimws(input$second_miles_comment) == "") {
          showNotification(
            "Please provide comments explaining your disagreement with the milestones",
            type = "warning",
            duration = 5
          )
          return()
        }
      }

      # Show processing notification
      notification_id <- showNotification(
        tagList(icon("spinner", class = "fa-spin"), " Submitting second review..."),
        duration = NULL
      )

      # Build REDCap payload
      tryCatch({
        res_info <- resident_data()$resident_info
        period_num <- current_period()
        period_name <- get_period_name(period_num)

        # gmed::get_redcap_instance keys on string level — pass res_info$Level
        # directly so PGY3 + "Graduating" resolves to instance 6.
        level_str <- res_info$Level

        # Calculate instance
        instance <- gmed::get_redcap_instance(
          level = level_str,
          period = period_name,
          review_type = "scheduled"
        )

        # Record the coach's original values alongside the reviewer's note,
        # since the milestone_entry values get overwritten below.
        miles_comment <- as.character(input$second_miles_comment %||% "")
        if (!is.null(changes)) {
          change_line <- paste0(
            "[Second reviewer changed milestones (coach → second): ",
            paste(sprintf("%s %s → %s", sr_short_code(changes$code),
                          ifelse(is.na(changes$coach), "blank", as.character(changes$coach)),
                          as.character(changes$second)), collapse = "; "),
            "]"
          )
          # Don't stack the same summary if the review is resubmitted
          miles_comment <- trimws(gsub("\\[Second reviewer changed milestones[^]]*\\]\\s*", "", miles_comment))
          miles_comment <- trimws(paste(change_line, miles_comment, sep = "\n"))
        }

        # Build second_review submission record
        second_review_record <- data.frame(
          record_id = res_info$record_id,
          redcap_repeat_instrument = "second_review",
          redcap_repeat_instance = instance,
          second_date = format(Sys.Date(), "%Y-%m-%d"),
          second_period = as.character(period_num),
          second_approve = as.character(input$second_approve),
          second_comments = as.character(input$second_comments %||% ""),
          second_miles_comment = miles_comment,
          second_review_complete = "2",
          stringsAsFactors = FALSE
        )

        # Submit to REDCap
        result <- tryCatch({
          res <- REDCapR::redcap_write_oneshot(
            ds = second_review_record,
            redcap_uri = REDCAP_CONFIG$url,
            token = REDCAP_CONFIG$rdm_token
          )

          list(
            success = res$success,
            message = if (res$success) "Second review submitted" else res$outcome_message
          )
        }, error = function(e) {
          list(success = FALSE, message = e$message)
        })

        # Write adjusted ratings onto the coach's milestone_entry instance for
        # this period (only the changed fields), so the CCC sees the agreed
        # numbers. Use the coach row's own instance when we have it.
        if (isTRUE(result$success) && !is.null(changes)) {
          coach_row <- coach_entry_row()
          mile_instance <- if (!is.null(coach_row) && "redcap_repeat_instance" %in% names(coach_row) &&
                               !is.na(coach_row$redcap_repeat_instance[1])) {
            coach_row$redcap_repeat_instance[1]
          } else instance

          mile_record <- data.frame(
            record_id = res_info$record_id,
            redcap_repeat_instrument = "milestone_entry",
            redcap_repeat_instance = mile_instance,
            stringsAsFactors = FALSE
          )
          for (i in seq_len(nrow(changes))) {
            mile_record[[paste0("rep_", changes$code[i])]] <- as.character(as.integer(changes$second[i]))
          }

          mile_result <- tryCatch({
            res <- REDCapR::redcap_write_oneshot(
              ds = mile_record,
              redcap_uri = REDCAP_CONFIG$url,
              token = REDCAP_CONFIG$rdm_token
            )
            list(success = res$success,
                 message = if (res$success) "Milestones updated" else res$outcome_message)
          }, error = function(e) list(success = FALSE, message = e$message))

          if (!isTRUE(mile_result$success)) {
            result <- list(
              success = FALSE,
              message = paste0("Second review saved, but the milestone changes were not: ",
                               mile_result$message)
            )
          }
        }

        # Remove processing notification
        removeNotification(notification_id)

        # Check result
        if (result$success) {
          showModal(modalDialog(
            title = tagList(
              icon("check-circle", class = "text-success"),
              " Second Review Submitted Successfully"
            ),
            size = "m",
            easyClose = TRUE,
            footer = tagList(
              modalButton("Close"),
              actionButton(
                session$ns("return_to_table"),
                "Return to Resident Table",
                class = "btn-primary"
              )
            ),

            div(
              h4("Submitted Second Review"),
              p(
                tags$strong("Resident: "), res_info$full_name, br(),
                tags$strong("Period: "), PERIOD_NAMES[period_num + 1], br(),
                tags$strong("Date: "), format(Sys.Date(), "%B %d, %Y"), br(),
                tags$strong("Approved Milestones: "), if (input$second_approve == "1") "Yes" else "No"
              ),
              hr(),
              p("Your second review has been successfully submitted to REDCap.")
            )
          ))

        } else {
          showNotification(
            tagList(
              icon("times-circle"),
              " Submission failed: ",
              result$message
            ),
            type = "error",
            duration = 15
          )
        }

      }, error = function(e) {
        removeNotification(notification_id)
        showNotification(
          tagList(
            icon("times-circle"),
            " Submission error: ",
            e$message
          ),
          type = "error",
          duration = 15
        )
      })
    })

    # Return reactive values
    return(
      list(
        back_to_table_clicked = back_to_table_clicked,
        post_submit_return    = post_submit_return_rv
      )
    )
  })
}
