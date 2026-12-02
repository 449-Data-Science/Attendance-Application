# Sign-in panel: UI pieces (the tab itself, icons, list rows).
# Styles are in www/signin.css, behaviour in www/signin.js.

signin_icon <- function(name) {
    paths <- list(
        user = paste0(
            '<circle cx="12" cy="8" r="4"/>',
            '<path d="M4 20c0-4 3.6-6.5 8-6.5s8 2.5 8 6.5"/>'
        ),
        trash = paste0(
            '<path d="M4 7h16"/>',
            '<path d="M9 7V4.5h6V7"/>',
            '<path d="M6.5 7l1 13h9l1-13"/>',
            '<path d="M10 11v5M14 11v5"/>'
        ),
        refresh = paste0(
            '<path d="M20 11a8 8 0 0 0-14.5-3.5L4 9"/>',
            '<path d="M4 4v5h5"/>',
            '<path d="M4 13a8 8 0 0 0 14.5 3.5L20 15"/>',
            '<path d="M20 20v-5h-5"/>'
        ),
        pin = paste0(
            '<path d="M12 21s7-6.2 7-11.5A7 7 0 0 0 5 9.5C5 14.8 12 21 12 21z"/>',
            '<circle cx="12" cy="9.5" r="2.5"/>'
        ),
        check = '<path d="M5 12.5l4.5 4.5L19 7.5"/>',
        alert = paste0(
            '<circle cx="12" cy="12" r="9"/>',
            '<path d="M12 7.5v5.5"/>',
            '<circle cx="12" cy="16.5" r=".8" fill="currentColor"/>'
        )
    )
    HTML(sprintf(
        paste0(
            '<svg class="icon icon-%s" viewBox="0 0 24 24" width="1em" height="1em" ',
            'fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" ',
            'stroke-linejoin="round" aria-hidden="true" focusable="false">%s</svg>'
        ),
        name, paths[[name]]
    ))
}

# The tab that gets inserted into the navbar when sign-in is allowed.
input_tab <- function() {
    tabPanel(
        title = "Input Data",
        value = "tab_input",
        div(
            class = "page-heading",
            span(class = "eyebrow", "Sign-in kiosk"),
            h1("Sign in or out")
        ),
        div(
            class = "row g-4",
            div(
                class = "col-12 col-lg-5",
                card(
                    class = "signin-card",
                    card_header("Student ID"),
                    card_body(
                        fillable = FALSE,
                        tags$label(`for` = "signin_id", class = "signin-label", "Enter or scan your ID"),
                        div(
                            class = "signin-field",
                            span(class = "signin-field__icon", signin_icon("user")),
                            tags$input(
                                id = "signin_id", type = "text", class = "signin-input",
                                inputmode = "numeric", autocomplete = "off", autocorrect = "off",
                                autocapitalize = "off", spellcheck = "false",
                                placeholder = "Student ID"
                            )
                        ),
                        tags$button(
                            id = "signin_go", type = "button",
                            class = "btn btn-primary btn-auth signin-go",
                            "Sign in / out"
                        ),
                        p(
                            class = "signin-hint",
                            "Your first sign-in of the day signs you in; the next one signs you out."
                        ),
                        uiOutput("signin_banner")
                    )
                )
            ),
            div(
                class = "col-12 col-lg-7",
                card(
                    class = "signin-card",
                    card_header("Last 5 entries"),
                    card_body(
                        fillable = FALSE,
                        uiOutput("signin_recent")
                    )
                )
            )
        )
    )
}

# One line in the "last entries" list.
recent_row <- function(r) {
    unregistered <- grepl("^#WD:", r$student)
    is_in <- isTRUE(r$status)
    
    tags$list(
        class = "recent-item",
        div(
            class = "recent-item__main",
            span(
                class = "recent-item__name",
                if (unregistered) strip_wd_prefix(r$student) else r$student
            ),
            if (unregistered) span(class = "recent-tag recent-tag--wd", "Not in roster"),
            span(
                class = paste("recent-tag", if (is_in) "recent-tag--in" else "recent-tag--out"),
                if (is.na(r$status)) "?" else if (is_in) "In" else "Out"
            )
        ),
        div(
            class = "recent-item__when",
            paste(fmt_day(r$date), "·", fmt_time12(r$time))
        ),
        tags$button(
            type = "button", class = "recent-del",
            `aria-label` = paste("Delete entry for", r$student),
            title = "Delete this entry",
            `data-row` = r$row, `data-student` = r$student,
            `data-time` = r$time, `data-date` = r$date,
            signin_icon("trash")
        )
    )
}

# Result banner under the sign-in button.
signin_banner_ui <- function(b) {
    if (is.null(b)) return(NULL)
    div(
        class = paste("signin-banner", paste0("signin-banner--", b$kind)),
        role = "status",
        signin_icon(if (b$kind == "error") "alert" else "check"),
        div(
            span(class = "signin-banner__title", b$title),
            if (!is.null(b$detail)) span(class = "signin-banner__detail", b$detail)
        )
    )
}