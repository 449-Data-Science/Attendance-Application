# Sign-in panel: logic + Google Sheets I/O
#
# Section 1 (pure helpers) has no Shiny and no network calls, so it can be
# tested on its own. Section 2 talks to the Google Sheets REST API directly
# (through gargle, which googlesheets4 already uses for auth) because
# googlesheets4 cannot write a time-of-day cell, and the Time column has to be
# a real time value for process_data() to keep working.
#
# Settings (SIGNIN_*) live in global.R.

`%or%` <- function(a, b) {
    if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

# =============================================================================
# 1. PURE HELPERS
# =============================================================================

# ---- IDs and the roster -------------------------------------------------------

# Roster IDs can arrive as numbers; make everything a plain trimmed string
# ("10002020", never "1e+07").
normalize_id <- function(x) {
    na <- is.na(x)
    out <- if (is.numeric(x)) {
        format(x, scientific = FALSE, trim = TRUE, digits = 15)
    } else {
        as.character(x)
    }
    out <- trimws(out)
    out[na] <- ""
    out
}

strip_wd_prefix <- function(id) sub("^#WD:", "", id, ignore.case = TRUE)

# Full name for a student ID, or NA when the ID is not in the roster.
# This is the same job as readExternalDictionary() in the Apps Script.
lookup_student <- function(
        id, roster_df = get("roster", envir = globalenv()),
        id_col = "MCPS Student ID", name_col = "Full Name"
        ) {
    id <- strip_wd_prefix(normalize_id(id))
    if (length(id) != 1 || !nzchar(id)) return(NA_character_)
    
    hit <- which(normalize_id(roster_df[[id_col]]) == id)
    if (!length(hit)) return(NA_character_)
    
    nm <- trimws(as.character(roster_df[[name_col]][hit]))
    nm <- nm[!is.na(nm) & nzchar(nm)]
    if (!length(nm)) NA_character_ else nm[1]
}

# ---- Location -----------------------------------------------------------------

# geosphere wants (longitude, latitude)
distance_to_site <- function(lat, lon, site = SIGNIN_LOCATION) {
    geosphere::distHaversine(c(lon, lat), c(site$lon, site$lat))
}

format_distance <- function(m) {
    if (is.na(m)) return("an unknown distance")
    if (m < 1000) sprintf("%.0f m", m) else sprintf("%.1f km", m / 1000)
}

# `geo` is what script.js sends: list(ok = TRUE, lat, lon, accuracy) on success
# or list(ok = FALSE, code, message) on failure. Returns the state the UI needs.
location_state <- function(geo, site = SIGNIN_LOCATION) {
    if (is.null(geo)) return(list(state = "waiting"))
    
    if (!isTRUE(geo$ok)) {
        code <- suppressWarnings(as.integer(geo$code))
        denied <- length(code) == 1 && !is.na(code) && code == 1L   # PERMISSION_DENIED
        return(list(
            state = if (denied) "denied" else "unavailable",
            message = as.character(geo$message %or% "")
        ))
    }
    
    if (anyNA(c(site$lat, site$lon, site$radius_m))) {
        return(list(state = "unconfigured"))
    }
    
    lat <- suppressWarnings(as.numeric(geo$lat))
    lon <- suppressWarnings(as.numeric(geo$lon))
    if (length(lat) != 1 || length(lon) != 1 || is.na(lat) || is.na(lon)) {
        return(list(state = "unavailable", message = "Received unreadable coordinates."))
    }
    
    d <- distance_to_site(lat, lon, site)
    list(
        state = if (d <= site$radius_m) "inside" else "outside",
        distance = d,
        accuracy = suppressWarnings(as.numeric(geo$accuracy %or% NA))
    )
}

# ---- Reading cells back from the sheet ---------------------------------------
# The API is asked for UNFORMATTED_VALUE, so dates/times arrive as serial
# numbers (days since 1899-12-30; a time of day is the fractional part). Cells
# that someone typed in as text are handled too.

sheet_epoch <- as.Date("1899-12-30")

serial_to_hms <- function(x) {
    if (is.na(x)) return(NA_character_)
    secs <- round((x %% 1) * 86400) %% 86400
    sprintf("%02d:%02d:%02d", secs %/% 3600, (secs %% 3600) %/% 60, secs %% 60)
}

# A cell arrives as list(value), or list(NULL) / list() when the sheet row is
# shorter than 4 columns. Returns one scalar, or NA when there is nothing there.
cell_value <- function(x) {
    if (is.null(x) || length(x) == 0) return(NA)
    v <- x[[1]]
    if (is.null(v) || length(v) == 0) NA else v
}

cell_to_chr <- function(x) {
    v <- cell_value(x)
    if (is.na(v)) "" else trimws(as.character(v))
}

cell_to_hms <- function(x) {
    v <- cell_value(x)
    if (is.na(v)) return(NA_character_)
    if (is.numeric(v)) return(serial_to_hms(v))
    
    v <- trimws(as.character(v))
    if (!nzchar(v)) return(NA_character_)
    
    # Check for AM/PM first: strptime ignores trailing text, so "3:42:10 PM"
    # would otherwise parse as 03:42:10 with the "%H" formats.
    fmts <- if (grepl("[ap]\\.?m", v, ignore.case = TRUE)) {
        c("%I:%M:%S %p", "%I:%M %p")
    } else {
        c("%H:%M:%S", "%H:%M")
    }
    for (fmt in fmts) {
        t <- strptime(v, fmt, tz = "UTC")
        if (!is.na(t)) return(format(t, "%H:%M:%S"))
    }
    NA_character_
}

cell_to_date <- function(x) {
    v <- cell_value(x)
    if (is.na(v)) return(NA_character_)
    if (is.numeric(v)) return(format(sheet_epoch + floor(v), "%Y-%m-%d"))
    
    v <- trimws(as.character(v))
    if (!nzchar(v)) return(NA_character_)
    for (fmt in c("%Y-%m-%d", "%m/%d/%Y", "%Y/%m/%d")) {
        d <- as.Date(v, format = fmt)
        if (!is.na(d)) return(format(d, "%Y-%m-%d"))
    }
    NA_character_
}

cell_to_status <- function(x) {
    v <- cell_value(x)
    if (is.na(v)) return(NA)
    if (is.logical(v)) return(v)
    s <- toupper(trimws(as.character(v)))
    if (identical(s, "Entering")) TRUE else if (identical(s, "Exiting")) FALSE else NA
}

# `values` = rows A1:D of the sheet as the API returns them (row 1 = header).
# Result keeps each entry's real sheet row number so it can be deleted later.
parse_signin_values <- function(values) {
    empty <- tibble::tibble(
        row = integer(), student = character(), time = character(),
        date = character(), status = logical()
    )
    if (length(values) < 2) return(empty)
    
    idx <- 2:length(values)
    cells <- lapply(values[idx], function(v) {
        v <- as.list(v)
        length(v) <- 4   # pad short rows with NULL
        v
    })
    
    out <- tibble::tibble(
        row = idx,
        student = vapply(cells, function(v) cell_to_chr(v[1]), character(1)),
        time = vapply(cells, function(v) cell_to_hms(v[2]), character(1)),
        date = vapply(cells, function(v) cell_to_date(v[3]), character(1)),
        status = vapply(cells, function(v) cell_to_status(v[4]), logical(1))
    )
    out[nzchar(out$student), , drop = FALSE]
}

# TRUE when row 1 is empty (or there are no rows at all) so a header can be written.
header_missing <- function(values) {
    if (length(values) == 0) return(TRUE)
    all(vapply(as.list(values[[1]]), function(cell) {
        is.na(cell_value(list(cell))) || !nzchar(trimws(as.character(cell_value(list(cell)))))
    }, logical(1)))
}

# ---- Sign-in rules ------------------------------------------------------------

# Status for a student's NEXT row: the 1st sign-in of a day is TRUE (here), the
# 2nd is FALSE (left), the 3rd TRUE again, and so on. Counted per day.
next_status <- function(signins, student, date) {
    n <- sum(signins$student == student & signins$date == date, na.rm = TRUE)
    n %% 2 == 0
}

# Who is signed in on `date`: replays that day's rows in order, like the
# "Who's here" branch of the Apps Script (but limited to one day, so a
# forgotten sign-out yesterday doesn't keep someone "here" today).
whos_here <- function(signins, date) {
    d <- signins[!is.na(signins$date) & signins$date == date, , drop = FALSE]
    present <- character(0)
    for (i in seq_len(nrow(d))) {
        s <- d$student[i]
        if (isTRUE(d$status[i])) {
            if (!(s %in% present)) present <- c(present, s)
        } else if (isFALSE(d$status[i])) {
            present <- setdiff(present, s)
        }
    }
    present
}

# After a row is deleted, later rows for the same student and day may have the
# wrong TRUE/FALSE. Returns the cells (sheet row + correct status) to rewrite.
plan_status_fixes <- function(signins, student, date) {
    rows <- which(signins$student == student & signins$date == date)
    expected <- rep_len(c(TRUE, FALSE), length(rows))
    wrong <- is.na(signins$status[rows]) | signins$status[rows] != expected
    tibble::tibble(row = signins$row[rows][wrong], status = expected[wrong])
}

# Locate an entry by what the person saw on screen, not just its row number --
# rows shift when someone else deletes above them. Returns the sheet row or NA.
find_entry <- function(signins, row, student, time, date) {
    same <- which(signins$student == student & signins$time == time & signins$date == date)
    exact <- same[signins$row[same] == row]
    if (length(exact)) return(signins$row[exact[1]])
    if (length(same)) return(signins$row[same[length(same)]])
    NA_integer_
}

# Newest first.
recent_entries <- function(signins, n = 5) {
    if (!nrow(signins)) return(signins)
    out <- signins[order(signins$row, decreasing = TRUE), , drop = FALSE]
    out[seq_len(min(n, nrow(out))), , drop = FALSE]
}

# ---- Display ------------------------------------------------------------------
fmt_time12 <- function(hms) {
    t <- strptime(hms, "%H:%M:%S", tz = "UTC")
    ifelse(is.na(t), hms, sub("^0", "", format(t, "%I:%M %p")))
}

fmt_day <- function(date_chr) {
    d <- as.Date(date_chr, format = "%Y-%m-%d")
    ifelse(is.na(d), date_chr, format(d, "%a %m/%d"))
}

# =============================================================================
# 2. GOOGLE SHEETS I/O
# =============================================================================

SHEETS_API <- "https://sheets.googleapis.com/"

# One request through gargle. Auth comes from the gs4_auth() call in global.R.
# The body is serialised here (digits = NA) because the default JSON encoding
# rounds numbers to 4 decimals, which would put the time of day off by seconds.
sheets_call <- function(method, path, params = list(), body = NULL) {
    req <- gargle::request_build(
        method = method,
        path = path,
        params = params,
        token = googlesheets4::gs4_token(),
        base_url = SHEETS_API
    )
    if (!is.null(body)) {
        req$body <- as.character(
            jsonlite::toJSON(body, auto_unbox = TRUE, digits = NA, null = "null")
        )
    }
    resp <- gargle::request_make(req, httr::content_type_json())
    gargle::response_process(resp)
}

signin_ss_id <- function() {
    as.character(googlesheets4::as_sheets_id(SIGNIN_SHEET))
}

# 'Who''s here'!A1:D  -- tab names are quoted, and a quote inside is doubled.
a1_range <- function(tab, cells) {
    paste0("'", gsub("'", "''", tab, fixed = TRUE), "'!", cells)
}

read_sheet_values <- function(ss_id, tab) {
    out <- sheets_call(
        "GET", "v4/spreadsheets/{spreadsheetId}/values:batchGet",
        params = list(
            spreadsheetId = ss_id,
            ranges = a1_range(tab, "A1:D"),
            valueRenderOption = "UNFORMATTED_VALUE",
            majorDimension = "ROWS"
        )
    )
    if (length(out$valueRanges) == 0) return(list())
    out$valueRanges[[1]]$values %or% list()
}

# Named numeric vector: tab title -> sheetId.
get_sheet_ids <- function(ss_id) {
    out <- sheets_call(
        "GET", "v4/spreadsheets/{spreadsheetId}",
        params = list(spreadsheetId = ss_id, fields = "sheets.properties(sheetId,title)")
    )
    ids <- vapply(out$sheets, function(s) as.numeric(s$properties$sheetId), numeric(1))
    names(ids) <- vapply(out$sheets, function(s) as.character(s$properties$title), character(1))
    ids
}

sheet_id_for <- function(ids, tab) {
    if (!tab %in% names(ids)) {
        stop(sprintf("The spreadsheet has no tab called \"%s\".", tab), call. = FALSE)
    }
    unname(ids[[tab]])
}

sheets_batch <- function(ss_id, requests) {
    sheets_call(
        "POST", "v4/spreadsheets/{spreadsheetId}:batchUpdate",
        params = list(spreadsheetId = ss_id),
        body = list(requests = requests)
    )
}

# ---- Cells (what the Apps Script's setValue() produced) -----------------------
text_cell <- function(x) list(userEnteredValue = list(stringValue = x))
bool_cell <- function(x) list(userEnteredValue = list(boolValue = x))

time_cell <- function(hms) {
    secs <- sum(as.numeric(strsplit(hms, ":", fixed = TRUE)[[1]]) * c(3600, 60, 1))
    list(
        userEnteredValue = list(numberValue = secs / 86400),
        userEnteredFormat = list(numberFormat = list(type = "TIME", pattern = "HH:mm:ss"))
    )
}

date_cell <- function(date_chr) {
    list(
        userEnteredValue = list(numberValue = as.numeric(as.Date(date_chr) - sheet_epoch)),
        userEnteredFormat = list(numberFormat = list(type = "DATE", pattern = "yyyy-mm-dd"))
    )
}

write_header <- function(ss_id, sheet_id) {
    sheets_batch(ss_id, list(list(updateCells = list(
        rows = list(list(values = lapply(
            c("StudentID", "Time", "Date", "Status"), text_cell
        ))),
        fields = "userEnteredValue",
        start = list(sheetId = sheet_id, rowIndex = 0, columnIndex = 0)
    ))))
}

# appendCells adds the row atomically after the last row of data.
append_signin_row <- function(ss_id, sheet_id, student, hms, date_chr, status) {
    sheets_batch(ss_id, list(list(appendCells = list(
        sheetId = sheet_id,
        rows = list(list(values = list(
            text_cell(student), time_cell(hms), date_cell(date_chr), bool_cell(status)
        ))),
        fields = "userEnteredValue,userEnteredFormat.numberFormat"
    ))))
}

delete_signin_row <- function(ss_id, sheet_id, row) {
    sheets_batch(ss_id, list(list(deleteDimension = list(range = list(
        sheetId = sheet_id, dimension = "ROWS", startIndex = row - 1, endIndex = row
    )))))
}

fix_status_cells <- function(ss_id, sheet_id, fixes) {
    reqs <- lapply(seq_len(nrow(fixes)), function(i) {
        list(updateCells = list(
            rows = list(list(values = list(bool_cell(fixes$status[i])))),
            fields = "userEnteredValue",
            start = list(sheetId = sheet_id, rowIndex = fixes$row[i] - 1, columnIndex = 3)
        ))
    })
    sheets_batch(ss_id, reqs)
}

# Rewrites column A of the "Who's here" tab (below the header). Never throws:
# a problem here must not make a sign-in look like it failed.
sync_whos_here <- function(ss_id, ids, signins, today = sheet_today()) {
    tab <- "Who's here"
    if (is.null(tab) || !nzchar(tab)) return(invisible(FALSE))
    
    tryCatch({
        if (!tab %in% names(ids)) {
            message("[sign-in] No tab called \"", tab, "\"; skipping the Who's here update.")
            return(invisible(FALSE))
        }
        sid <- sheet_id_for(ids, tab)
        present <- whos_here(signins, today)
        
        reqs <- list(list(updateCells = list(   # clear A2:A
            range = list(sheetId = sid, startRowIndex = 1, startColumnIndex = 0, endColumnIndex = 1),
            fields = "userEnteredValue"
        )))
        if (length(present)) {
            reqs[[2]] <- list(updateCells = list(
                rows = lapply(present, function(p) list(values = list(text_cell(p)))),
                fields = "userEnteredValue",
                start = list(sheetId = sid, rowIndex = 1, columnIndex = 0)
            ))
        }
        sheets_batch(ss_id, reqs)
        invisible(TRUE)
    }, error = function(e) {
        message("[sign-in] Who's here update failed: ", conditionMessage(e))
        invisible(FALSE)
    })
}

sheet_today <- function(now = Sys.time()) format(now, "%Y-%m-%d", tz = "America/New_York")
sheet_clock <- function(now = Sys.time()) format(now, "%H:%M:%S", tz = "America/New_York")

# ---- Actions the server calls -------------------------------------------------
# These throw on failure; the server turns that into a friendly message.

fetch_signins <- function() {
    ss <- signin_ss_id()
    values <- read_sheet_values(ss, "Sign-ins")
    list(ss = ss, rows = parse_signin_values(values), header_missing = header_missing(values))
}

# Records one sign-in/out. Throws only if the row could NOT be written; once
# the row is in, later hiccups (re-reading, Who's here) just return rows = NULL.
signin_record <- function(student, now = Sys.time()) {
    cur <- fetch_signins()
    ids <- get_sheet_ids(cur$ss)
    sid <- sheet_id_for(ids, "Sign-ins")
    if (cur$header_missing) write_header(cur$ss, sid)
    
    date <- sheet_today(now)
    hms <- sheet_clock(now)
    status <- next_status(cur$rows, student, date)
    append_signin_row(cur$ss, sid, student, hms, date, status)
    
    rows <- tryCatch(fetch_signins()$rows, error = function(e) NULL)
    if (!is.null(rows)) sync_whos_here(cur$ss, ids, rows, date)
    list(status = status, time = hms, date = date, rows = rows)
}

# Deletes the entry the person saw (see find_entry). Throws only if the delete
# itself fails. found = FALSE means the entry was already gone/changed.
signin_delete <- function(row, student, time, date) {
    cur <- fetch_signins()
    target <- find_entry(cur$rows, row, student, time, date)
    if (is.na(target)) return(list(found = FALSE, rows = cur$rows))
    
    ids <- get_sheet_ids(cur$ss)
    sid <- sheet_id_for(ids, "Sign-ins")
    delete_signin_row(cur$ss, sid, target)
    
    rows <- tryCatch({
        after <- fetch_signins()$rows
        fixes <- plan_status_fixes(after, student, date)
        if (nrow(fixes)) {
            fix_status_cells(cur$ss, sid, fixes)
            after <- fetch_signins()$rows
        }
        after
    }, error = function(e) {
        message("[sign-in] Post-delete cleanup failed: ", conditionMessage(e))
        NULL
    })
    if (!is.null(rows)) sync_whos_here(cur$ss, ids, rows)
    list(found = TRUE, rows = rows)
}

# Run from the R console to check the connection and how the sheet parses:
#   signin_selftest()
signin_selftest <- function() {
    cur <- fetch_signins()
    cat("Spreadsheet id :", cur$ss, "\n")
    cat("Tabs           :", paste(names(get_sheet_ids(cur$ss)), collapse = ", "), "\n")
    cat("Header missing :", cur$header_missing, "\n")
    cat("Parsed rows    :", nrow(cur$rows), "\n")
    print(utils::tail(cur$rows, 8))
    invisible(cur)
}
