#' @export
#' @noRd
`prettyString` <-
function(string.vector, string.width = 80, repeat.space = 5, separator = ",", sufnec = "",
         outcome = "", cases = FALSE, label = NULL) {

    comma <- separator == ","
    if (length(string.vector) == 1L && is.null(label) && !(comma && cases)) {
        if (nchar(encodeString(paste(string.vector, sufnec, outcome))) >= string.width) {
            split <- if (comma) " ?, " else paste0(" \\", separator, " ")
            string.vector <- unlist(strsplit(string.vector, split, useBytes = TRUE))
        }
    }

    if (is.null(label) && length(string.vector) <= 1L) {
        if (outcome == "") {
            return(string.vector[1L])
        }
        return(paste(string.vector[1L], sufnec, outcome))
    }
    if (!length(string.vector)) {
        return(label)
    }

    if (!is.null(label) && missing(repeat.space)) {
        repeat.space <- nchar(label, type = "width") + 1L
    }
    indent <- strrep(" ", repeat.space)
    sep <- separator
    if (!is.element(separator, c(",", ";"))) {
        sep <- paste0(" ", separator)
    }

    pieces <- string.vector
    if (comma) {
        widths <- nchar(string.vector, type = "width", keepNA = FALSE)
    }
    else {
        widths <- nchar(encodeString(string.vector))
    }
    used <- widths[1L]
    # With a label, string.width includes the label and any continuation indent.
    # Otherwise callers already subtract their margin from string.width.
    margin <- 0L
    if (!is.null(label)) {
        margin <- repeat.space
        used <- nchar(label, type = "width") + 1L + used
        if (used + (comma && length(pieces) > 1L) > string.width) {
            pieces[1L] <- paste0(label, "\n", indent, string.vector[1L])
            used <- margin + widths[1L]
        }
        else {
            pieces[1L] <- paste(label, string.vector[1L])
        }
    }

    for (j in seq_along(pieces)[-1L]) {
        next.width <- used + nchar(sep) + 1L + widths[j]
        if (comma) {
            # A nonfinal case needs room for its trailing comma.
            wrap <- next.width + (j < length(pieces)) > string.width
        }
        else if (separator == ";") {
            wrap <- used >= string.width
        }
        else {
            wrap <- next.width >= string.width
        }

        if (wrap) {
            pieces[j] <- paste0(sep, "\n", indent, string.vector[j])
            used <- margin + widths[j]
        }
        else {
            pieces[j] <- paste(sep, string.vector[j])
            used <- next.width
        }
    }

    result <- paste0(pieces, collapse = "")
    if (outcome != "") {
        suffix <- paste(sufnec, outcome)
        if (used + 1L + nchar(encodeString(suffix)) >= string.width) {
            return(paste0(result, "\n", indent, suffix))
        }
        return(paste(result, suffix))
    }
    result
}
