#' Replace text in a string
#'
#' Provides an improved method to replace strings, compared to function
#' \bold{\code{gsub}()} in package \bold{\pkg{base}}.
#'
#' @name replaceText
#' @rdname replaceText
#' @rawRd
#' \usage{
#' replaceText(
#'     expression = "", target = "", replacement = "", protect = "",
#'     boolean = FALSE, ...)
#' }
#'
#' \arguments{
#'   \item{expression}{Character string, usually a SOP - sum of products expression.}
#'   \item{target}{Character vector or a string containing the text to be replaced.}
#'   \item{replacement}{Character vector or a string containing the text to replace with.}
#'   \item{protect}{Character vector or a string containing the text to protect.}
#'   \item{boolean}{Treat characters in a boolean way, using upper and lower case letters.}
#'   \item{...}{Other arguments, from and to other functions.}
#' }
#'
#' \details{
#' If the input expression is "J*JSR", and the task is to replace "J" with "A" and "JSR" with
#' "B", function \bold{\code{gsub}()} is not very useful since the letter "J" is
#' found in multiple places, including the second target.
#'
#' This function finds the exact location(s) of each target in the input string, starting with
#' those having the largest number of characters, making sure the locations are unique. For
#' instance, the target "JSR" is found on the location from 3 to 5, while the target "J" is
#' is found on two locations 1 and 3, but 3 was already identified in the previously found
#' location for the larger target.
#'
#' In addition, this function can also deal with target strings containing spaces.
#' }
#'
#'
#' \value{
#' The original string, replacing the target text with its replacement.
#' }
#'
#' \author{
#' Adrian Dusa
#' }
#'
#'
#' \examples{
#' replaceText("J*JSR", "J, JSR", "A, B")
#'
#' # same output, on input expresions containing spaces
#' replaceText("J*JS R", "J, JS R", "A, B")
#'
#' # works even with Boolean expressions, where lower case
#' # letters signal the absence of the causal condition
#' replaceText("DEV + urb*LIT", "DEV, URB, LIT", "A, B, C", boolean = TRUE)
#' }
#'
#' \keyword{functions}
NULL
#' @export
    replaceText <- function(
        expression, target = "", replacement = "", protect = "",
        boolean = FALSE, ...
    ) {

        dots <- list(...)
        if (!is.character(target)) {
            stopError("The argument <target> should be character.")
        }

        if (!is.character(replacement)) {
            stopError("The argument <replacement> should be character.")
        }

        if (!isTRUE(dots$checknone)) {
            if (length(target) == 1 && !isFALSE(dots$checktarget)) {
                target <- splitstr(target)
            }

            if (length(replacement) == 1) replacement <- splitstr(replacement)

            if (length(protect) == 1) protect <- splitstr(protect)
        }

        if (length(target) != length(replacement)) {
            stopError("Length of target different from the length of replacement.")
        }

        torder <- order(nchar(target), decreasing = TRUE)
        tuplow <- target[torder]
        ruplow <- replacement[torder]

        protect <- protect[order(nchar(protect), decreasing = TRUE)]

        if (
            all(target == toupper(target)) &
            all(expression != toupper(expression)) &
            !any(grepl("~", expression))
        ) {
            boolean <- TRUE
        }

        if (boolean) {
            tuplow <- rep(toupper(tuplow), each = 2)
            ruplow <- rep(toupper(ruplow), each = 2)
            tuplow[seq(2, length(tuplow), by = 2)] <- tolower(tuplow[seq(2, length(tuplow), by = 2)])
            ruplow[seq(2, length(ruplow), by = 2)] <- tolower(ruplow[seq(2, length(ruplow), by = 2)])

            torder <- order(nchar(tuplow), decreasing = TRUE)
            tuplow <- tuplow[torder]
            ruplow <- ruplow[torder]
        }

        getPositions <- function(expression, x, y = NULL, protect = NULL) {
            if (!length(x) || identical(x, "")) {
                return(NULL)
            }

            text <- expression[1L]
            occupied <- logical(nchar(text))
            for (i in seq_along(protect$start)) {
                occupied[protect$start[i]:protect$end[i]] <- TRUE
            }

            width <- nchar(x)
            literal <- width > 0L & !grepl("[+?()|^$\\\\]", x)
            first <- last <- vector("list", length(x))
            for (i in seq_along(x)) {
                if (isTRUE(literal[i])) {
                    starts <- as.integer(gregexpr(x[i], text, fixed = TRUE)[[1L]])
                }
                else {
                    escx <- gsub("([][{}*\\.])", "\\\\\\1", x[i])
                    starts <- as.integer(gregexpr(escx, text)[[1L]])
                }
                if (starts[1L] < 0L) {
                    next
                }

                ends <- starts + width[i] - 1L
                if (any(occupied)) {
                    used <- c(0L, cumsum(occupied))
                    keep <- used[pmin.int(ends, length(occupied)) + 1L] == used[starts]
                    starts <- starts[keep]
                    ends <- ends[keep]
                }
                if (!length(starts)) {
                    next
                }

                # Adjacent matches of one target form one replacement span.
                separate <- starts[-1L] > ends[-length(ends)] + 1L
                first[[i]] <- starts[c(TRUE, separate)]
                last[[i]] <- ends[c(separate, TRUE)]
                if (i < length(x)) {
                    for (j in seq_along(first[[i]])) {
                        occupied[first[[i]][j]:last[[i]][j]] <- TRUE
                    }
                }
            }

            starts <- unlist(first, use.names = FALSE)
            if (!length(starts)) {
                return(NULL)
            }

            counts <- lengths(first)
            values <- NULL
            if (!is.null(y)) {
                matched <- which(counts > 0L)
                values <- vapply(y[matched], identity, character(1))
                values <- rep.int(values, counts[matched])
            }
            list(start = starts, end = unlist(last, use.names = FALSE), value = values)
        }

        posprotect <- NULL
        if (!identical(protect, "")) {
            larger <- tuplow[nchar(tuplow) > max(nchar(protect))]
            if (length(larger) > 0) {
                posprotect <- getPositions(
                    expression,
                    x = larger
                )
            }
        }

        posprotect <- getPositions(
            expression,
            x = protect,
            protect = posprotect
        )

        positions <- getPositions(
            expression,
            x = tuplow,
            y = ruplow,
            protect = posprotect
        )

        if (length(positions)) {
            index <- order(positions$start)
            starts <- positions$start[index]
            ends <- positions$end[index]
            values <- positions$value[index]
            text <- paste(expression, collapse = "")
            gaps <- substring(text, c(1L, ends + 1L), c(starts - 1L, nchar(text)))
            expression <- paste0(
                c(rbind(gaps[-length(gaps)], values), gaps[length(gaps)]),
                collapse = ""
            )
        }

        return(expression)
    }
