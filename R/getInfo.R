#' @export
`getInfo` <- function(data, ...) {

    dots <- list(...)

    if (is.matrix(data)) {
        data <- as.data.frame(data)
    }

    dc.code <- unique(unlist(lapply(data, function(x) {
        if (is.numeric(x) && wholeNumeric(x)) {
            return(x[x < 0])
        }
        else if (is.double(x) && is.null(attributes(x))) {
            return(character())
        }
        else {
            return(as.character(x[is.element(x, c("-", "dc"))]))
        }
    })))

    # Complete numeric columns without temporal codes need no recoding.
    if (
        !length(dc.code) && identical(class(data), "data.frame") &&
        ncol(data) > 0L && nrow(data) > 0L &&
        all(vapply(data, function(x) {
            is.numeric(x) && is.null(attributes(x)) && !anyNA(x)
        }, logical(1)))
    ) {
        info <- numericInfo(data)
        flags <- logical(ncol(data))
        names(flags) <- names(data)

        return(list(
            data = data,
            fuzzy.cc = info$fuzzy.cc,
            hastime = logical(ncol(data)),
            factor = flags,
            declared = flags,
            categories = list(),
            dc.code = dc.code,
            noflevels = info$noflevels
        ))
    }

    fuzzy.cc <- logical(ncol(data))
    hastime <- logical(ncol(data))
    factor <- sapply(data, is.factor)
    declared <- sapply(data, function(x) inherits(x, "declared"))

    noflevels <- getLevels(data)
    attributes(noflevels) <- NULL

    for (i in seq(ncol(data))) {
        cc <- data[, i]
        label <- attr(cc, "label", exact = TRUE)
        labels <- attr(cc, "labels", exact = TRUE)

        if (is.factor(cc)) {
            cc <- as.character(cc)
        }

        if (length(dc.code) > 0 && any(is.element(cc, dc.code))) {
            cc[is.element(cc, dc.code)] <- -1
        }

        if (possibleNumeric(cc)) {
            cc <- asNumeric(cc)

            fuzzy.cc[i] <- any(na.omit(cc) %% 1 > 0)
            if (!fuzzy.cc[i] & !anyNA(cc)) {
                if (any(na.omit(cc) < 0)) {
                    hastime[i] <- TRUE
                    noflevels[i] <- max(noflevels[i], max(cc) + 2)
                    cc[cc < 0] <- noflevels[i] - 1
                }
            }

            if (declared[i]) {
                attr(cc, "label") <- label
                attr(cc, "labels") <- labels
                class(cc) <- c("declared", class(cc))
            }

            if (!factor[i] || hastime[i]) {
                data[[i]] <- cc
            }
        }
    }


    factor <- factor & !hastime

    categories <- list()
    columns <- colnames(data)

    if (any(factor | declared)) {
        for (i in which(factor | declared)) {
            if (factor[i]) {
                fuzzy.cc[i] <- FALSE
                categories[[columns[i]]] <- levels(data[, i])
                # the data MUST begin with 0 and MUST be incremented by 1 for each level...!
                data[, i] <- as.numeric(data[, i]) - 1
            }
            else {

                x <- data[, i]
                labels <- attr(x, "labels", exact = TRUE)
                if (fuzzy.cc[i]) {
                    if (length(setdiff(0:1, labels) > 0)) {
                        stopError("Declared fuzzy columns should have labels for the end points.")
                    }
                } else if (length(setdiff(x, labels)) > 0) {
                    stopError("Declared columns should have labels for all values.")
                }

                categories[[columns[i]]] <- names(sort(labels))
            }
        }
    }

    return(
        list(
            data = data,
            fuzzy.cc = fuzzy.cc,
            hastime = hastime,
            factor = factor,
            declared = declared,
            categories = categories,
            dc.code = dc.code,
            noflevels = noflevels
        )
    )
}
