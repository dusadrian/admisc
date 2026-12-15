#' @export
`checkMV` <- function(
    expression, snames = "", noflevels = NULL, data = NULL, use.labels = FALSE, categories = list(), ..., .info = getInfo(data)
) {
    
    curly <- any(grepl("[{]", expression))
    # check to see if opened brackets have closing brackets
    if (length(unlist(gregexpr(ifelse(curly, "[{]+", "\\[+"), expression))) != length(unlist(gregexpr(ifelse(curly, "[}]+", "\\]+"), expression)))) {
        stopError("Incorrect expression, opened and closed brackets don't match.")
    }

    dots <- list(...)

    if (is.element("categorical", names(dots))) {
        use.labels <- dots$categorical
        dots$categorical <- NULL
    }

    products <- NULL
    if (isTRUE(dots$.returnProducts)) {
        products <- splitMVProducts(expression, curly)
    }

    if (is.null(products)) {
        tempexpr <- gsub("[*|,|;|(|)]", "", expression)
        brackets <- if (curly) curlyBrackets else squareBrackets
        insb <- brackets(gsub("[*|(|)]", "", expression))
        tempexpr <- brackets(tempexpr, outside = TRUE)

        if (length(insb) != length(tempexpr)) {
            error <- TRUE
            if (use.labels) {
                tempexpr2 <- tempexpr[!is.element(tempexpr, names(unlist(unname(categories))))]
                error <- length(insb) != length(tempexpr2)
            }

            if (error) {
                stopError("Incorrect expression, some set names do not have brackets.")
            }
        }

        if (any(grepl("[a-zA-Z]", gsub("[,|;]", "", insb)))) {
            stopError("Invalid [multi]values, levels should be numeric.")
        }
    }
    
    if (is.null(data)) {
        if (is.null(noflevels)) {
            if (any(hastilde(expression))) {
                stopError("Negating a multivalue condition requires the number of levels.")
            }
        }
        else {
            if (identical(snames, "")) {
                stopError("Cannot verify the number of levels without the set names.")
            }
            
            snames <- splitstr(snames)
            noflevels <- levelsPerSet(noflevels, length(snames))

            if (length(snames) != length(noflevels)) {
                stopError("Length of the set names differs from the length of the number of levels.")
            }
            
            if (!is.null(products)) {
                values <- unlist(products, recursive = FALSE)
                tempexpr <- names(values)
            }
            positions <- match(notilde(tempexpr), snames)
            for (i in seq(length(tempexpr))) {
                if (is.na(positions[i])) {
                    stopError(sprintf("Condition %s not present in the set names.", tempexpr[i]))
                }
                if (is.null(products)) {
                    levels <- asNumeric(splitstr(insb[i]))
                }
                else {
                    levels <- values[[i]]
                }
                if (max(levels) > noflevels[positions[i]] - 1) {
                    stopError(sprintf("Levels outside the number of levels for condition %s.", tempexpr[i]))
                }
            }
        }
    }
    
    for (i in seq(length(expression))) {
        checkValid(
            expression = expression[i],
            snames = "something", # doesn't matter here
            data = data,
            categories = categories, .info = .info
        )
    }

    invisible(products)
}

# Keep the signed names and numeric levels together through validation and
# translation. Leave labels and irregular bracket syntax to the general parser.
splitMVProducts <- function(expression, curly = FALSE) {
    pp <- unlist(strsplit(expression, "+", fixed = TRUE), use.names = FALSE)
    brackets <- if (curly) "\\{[0-9]+(,[0-9]+)*\\}" else "\\[[0-9]+(,[0-9]+)*\\]"
    pattern <- paste0("^(~?[A-Za-z_][A-Za-z0-9_.]*", brackets, ")+$")
    if (!length(pp) || !all(grepl(pattern, pp))) {
        return(NULL)
    }

    parts <- strsplit(pp, if (curly) "[{}]" else "[][]")
    lapply(parts, function(x) {
        values <- strsplit(x[c(FALSE, TRUE)], ",", fixed = TRUE)
        values <- lapply(values, as.numeric)
        names(values) <- x[c(TRUE, FALSE)]
        return(values)
    })
}
