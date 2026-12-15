#' @export
`possibleNumeric` <- function(x, each = FALSE) {

    nax <- is.na(x)

    if (all(nax)) {
        if (each) {
            return(rep(NA, length(x)))
        }

        return(FALSE)
    }

    if (is.logical(x)) {
        if (each) {
            result <- logical(length(x))
            result[nax] <- NA
            return(result)
        }

        return(FALSE)
    }

    if (inherits(x, "haven_labelled") || inherits(x, "declared")) {
        num <- Recall(unclass(x), each = each)

        labels <- attr(x, "labels", exact = TRUE)
        if (!is.null(labels) && !each && num) {
            return(Recall(labels))
        }

        return(num)
    }

    if (is.numeric(x)) {
        if (each) {
            result <- rep(NA, length(x))
            result[!nax] <- TRUE
            return(result)
        }

        return(TRUE)
    }

    if (is.factor(x)) {
        x <- as.character(x)
    }

    if (isPrintableASCII(x)) {
        result <- !is.na(suppressWarnings(as.numeric(x)))
        result[nax] <- NA
        if (each) {
            return(result)
        }
        return(all(result, na.rm = TRUE))
    }

    x <- gsub(
        "\u00a0", # multibyte space
        " ",
        gsub(
            "\u009d", # weird zero length character
            "",
            x
        )
    )
    multibyte <- grepl("[^!-~ ]", x)

    result <- rep(NA, length(x))
    if (any(multibyte)) {
        result[multibyte] <- FALSE
    }

    if (sum(nax) < length(x)) {
        eachx <- suppressWarnings(as.numeric(x[!nax & !multibyte]))
        result[!nax & !multibyte] <- !is.na(eachx)
    }

    if (each | length(x) == 1) {
        return(result)
    }

    return(all(result[!nax]))
}
