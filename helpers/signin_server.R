# Sign-in panel: server logic. Called once from server():
#   signin_server(input, output, session, login)
# `login` is the admin-login reactiveVal already in server.R.

signin_server <- function(input, output, session, login) {
    rows       <- reactiveVal(NULL)    # parsed sign-in sheet (tibble) or NULL
    load_error <- reactiveVal(FALSE)
    banner     <- reactiveVal(NULL)
    busy       <- reactiveVal(FALSE)
    pending_id <- reactiveVal(NULL)    # ID waiting on the "not in roster" pop-up
    pending_del <- reactiveVal(NULL)   # entry waiting on the delete confirmation
    tab_shown  <- reactiveVal(FALSE)
    
    # ---- Location --------------------------------------------------------------
    loc <- reactive(location_state(input$geo))
    
    admin_bypass <- reactive(FALSE) #reactive(isTRUE(login()))
    can_sign_in  <- reactive(admin_bypass() || identical(loc()$state, "inside"))
    
    # Tell people why the panel isn't there when it's a fixable problem.
    output$signin_location_note <- renderUI({
        st <- loc()$state
        msg <- switch(
            st,
            denied = "Location access is blocked, so the sign-in panel can't tell where you are. Allow location for this site in your browser settings, then reload.",
            unavailable = "Couldn't read your location, so the sign-in panel is hidden. Check that location services are on, then reload.",
            NULL
        )
        if (is.null(msg) || can_sign_in()) return(NULL)
        div(class = "signin-note", role = "status", signin_icon("pin"), span(msg))
    })
    
    # ---- Show / hide the Input Data tab ------------------------------------------
    observe({
        show <- can_sign_in()
        shown <- isolate(tab_shown())
        
        if (show && !shown) {
            insertTab("main_nav", input_tab(), target = "Front Page",
                      position = "after", select = !admin_bypass())
            tab_shown(TRUE)
            refresh_rows()
        } else if (!show && shown) {
            if (identical(isolate(input$main_nav), "tab_input")) {
                updateNavbarPage(session, "main_nav", selected = "Front Page")
            }
            removeTab("main_nav", "tab_input")
            tab_shown(FALSE)
        }
    })
    
    # ---- Loading the sheet -------------------------------------------------------
    refresh_rows <- function() {
        res <- tryCatch(fetch_signins()$rows, error = function(e) {
            message("[sign-in] Could not read the sign-in sheet: ", conditionMessage(e))
            NULL
        })
        load_error(is.null(res))
        if (!is.null(res)) rows(res)
        invisible(res)
    }
    
    observeEvent(input$signin_refresh, refresh_rows())
    
    # ---- Last 5 entries ----------------------------------------------------------
    output$signin_recent <- renderUI({
        if (load_error()) {
            return(div(
                class = "recent-empty",
                p("Couldn't load the sign-in sheet."),
                tags$button(
                    type = "button", class = "btn btn-outline-primary recent-retry",
                    onclick = "Shiny.setInputValue('signin_refresh', Date.now(), {priority: 'event'})",
                    signin_icon("refresh"), " Try again"
                )
            ))
        }
        r <- rows()
        if (is.null(r)) return(div(class = "recent-empty", p("Loading…")))
        
        last <- recent_entries(r, SIGNIN_RECENT_N)
        if (!nrow(last)) {
            return(div(class = "recent-empty", p("No sign-ins yet.")))
        }
        tags$ul(
            class = "recent-list",
            lapply(seq_len(nrow(last)), function(i) recent_row(last[i, ]))
        )
    })
    
    output$signin_banner <- renderUI(signin_banner_ui(banner()))
    
    # ---- Signing in --------------------------------------------------------------
    do_signin <- function(student, shown_name) {
        busy(TRUE)
        on.exit(busy(FALSE), add = TRUE)
        
        res <- tryCatch(signin_record(student), error = function(e) {
            message("[sign-in] Write failed: ", conditionMessage(e))
            NULL
        })
        
        if (is.null(res)) {
            banner(list(
                kind = "error",
                title = "That didn't save",
                detail = "Check your connection and try again."
            ))
            return(invisible(FALSE))   # leave the ID in the box so they can retry
        }
        
        banner(list(
            kind = if (res$status) "in" else "out",
            title = if (res$status) paste0("Signed in, ", shown_name) else paste0("Signed out, ", shown_name),
            detail = paste("Recorded at", fmt_time12(res$time))
        ))
        if (is.null(res$rows)) refresh_rows() else { rows(res$rows); load_error(FALSE) }
        session$sendCustomMessage("signin_clear", list())
        invisible(TRUE)
    }
    
    observeEvent(input$signin_submit, {
        if (busy()) return()
        if (!can_sign_in()) {
            banner(list(kind = "error", title = "Sign-in isn't available here"))
            return()
        }
        
        id <- normalize_id(input$signin_submit$id)
        if (!nzchar(id)) {
            banner(list(kind = "error", title = "Type your student ID first"))
            session$sendCustomMessage("signin_focus", list())
            return()
        }
        
        name <- lookup_student(id)
        if (is.na(name)) {
            pending_id(strip_wd_prefix(id))
            showModal(modalDialog(
                class = "signin-modal",
                title = tagList(signin_icon("alert"), "ID not in the roster"),
                p(
                    "The ID ", tags$strong(strip_wd_prefix(id)),
                    " isn't registered in the roster."
                ),
                p(
                    class = "signin-modal__sub",
                    "If you mistyped it, go back and fix it. Otherwise it will be recorded as ",
                    tags$code(paste0("#WD:", strip_wd_prefix(id))), "."
                ),
                footer = tagList(
                    actionButton("wd_change", "Change ID", class = "btn-outline-primary"),
                    actionButton("wd_push", "Sign in anyway", class = "btn-primary")
                ),
                easyClose = FALSE, size = "s"
            ))
            return()
        }
        
        do_signin(name, name)
    })
    
    observeEvent(input$wd_change, {
        removeModal()
        pending_id(NULL)
        session$sendCustomMessage("signin_focus", list(select = TRUE))
    })
    
    observeEvent(input$wd_push, {
        removeModal()
        id <- pending_id()
        pending_id(NULL)
        if (is.null(id) || busy() || !can_sign_in()) return()
        do_signin(paste0("#WD:", id), id)
    })
    
    # ---- Deleting ----------------------------------------------------------------
    observeEvent(input$signin_delete_req, {
        d <- input$signin_delete_req
        pending_del(list(
            row = as.integer(d$row), student = as.character(d$student),
            time = as.character(d$time), date = as.character(d$date)
        ))
        shown <- strip_wd_prefix(d$student)
        showModal(modalDialog(
            class = "signin-modal",
            title = tagList(signin_icon("trash"), "Delete this entry?"),
            p(tags$strong(shown), " at ", fmt_time12(d$time), " on ", fmt_day(d$date), "."),
            p(class = "signin-modal__sub",
              "This removes the row from the sign-in sheet."),
            footer = tagList(
                actionButton("del_cancel", "Keep it", class = "btn-outline-primary"),
                actionButton("del_ok", "Delete", class = "btn-primary")
            ),
            easyClose = FALSE, size = "s"
        ))
    })
    
    observeEvent(input$del_cancel, {
        removeModal()
        pending_del(NULL)
    })
    
    observeEvent(input$del_ok, {
        removeModal()
        d <- pending_del()
        pending_del(NULL)
        if (is.null(d) || busy() || !can_sign_in()) return()
        
        busy(TRUE)
        on.exit(busy(FALSE), add = TRUE)
        
        res <- tryCatch(
            signin_delete(d$row, d$student, d$time, d$date),
            error = function(e) {
                message("[sign-in] Delete failed: ", conditionMessage(e))
                NULL
            }
        )
        
        if (is.null(res)) {
            banner(list(kind = "error", title = "That didn't delete",
                        detail = "Check your connection and try again."))
        } else if (!res$found) {
            banner(list(kind = "error", title = "Entry already gone",
                        detail = "The list has been refreshed."))
            if (!is.null(res$rows)) rows(res$rows)
        } else {
            banner(list(kind = "out", title = "Entry deleted",
                        detail = paste0("Removed ", strip_wd_prefix(d$student), "'s entry.")))
            if (is.null(res$rows)) refresh_rows() else rows(res$rows)
        }
    })
}