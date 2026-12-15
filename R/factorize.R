#' Factorize Boolean expressions
#'
#' This function finds all combinations of common factors in a Boolean expression
#' written in SOP - sum of products. It makes use of the function
#' \bold{\code{\link{simplify}()}}, which uses the function
#' \bold{\code{\link[QCA]{minimize}()}} from package \bold{\pkg{QCA}}). Users are
#' highly encouraged to install and load that package, despite not being present
#' in the Imports field (due to circular dependency issues).
#'
#' @name factorize
#' @rdname factorize
#' @usage factorize(input, snames = "", noflevels = NULL, pos = FALSE, ...)
#'
#' @param input A string representing a SOP expression, or a minimization
#'   object of class `"qca"`.
#' @param snames A string containing the sets' names, separated by commas.
#' @param noflevels A single number of levels shared by all sets, or a numeric
#'   vector giving the number of levels for each set in `snames` order.
#' @param pos Logical, if possible factorize using product(s) of sums.
#' @param ... Other arguments (mainly for backwards compatibility).
#'
#' @details
#' Factorization is a process of finding common factors in a Boolean expression,
#' written in SOP - sum of products. Whenever possible, the factorization can also
#' be performed in a POS - product of sums form.
#'
#' Conjunctions should preferably be indicated with a star `*` sign, but this is not
#' necessary when conditions have single letters or when the expression is expressed in
#' multi-value notation.
#'
#' The argument **`snames`** is only needed when conjunctions are not indicated by
#' any sign, and the set names have more than one letter each (see function
#' `translate()` for more details).
#'
#' The number of levels in **`noflevels`** is needed only when negating multivalue
#' conditions, and it should complement the **`snames`** argument.
#'
#' If **`input`** is an object of class `"qca"` (the result of the
#' function `minimize()` from package **QCA**), a factorization is performed
#' for each of the minimized solutions.
#'
#' @return A named list, each component containing all possible factorizations of
#'   the input expression(s), found in the name(s).
#'
#' @author Adrian Dusa
#'
#' @references
#' Ragin, C.C. (1987) *The Comparative Method. Moving beyond qualitative and
#' quantitative strategies*, Berkeley: University of California Press
#'
#' @seealso \code{\link{translate}}
#'
#' @examples
#' # typical example with redundant conditions
#' factorize(a~b~cd + a~bc~d + a~bcd + abc~d)
#'
#' # results presented in alphabetical order
#' factorize(~one*two*~four + ~one*three + three*~four)
#'
#' # to preserve a certain order of the set names
#' factorize(~one*two*~four + ~one*three + three*~four,
#'           snames = c(one, two, three, four))
#'
#' # using pos - products of sums
#' factorize(~a~c + ~ad + ~b~c + ~bd, pos = TRUE)
#'
#' \dontrun{
#' # make sure the package QCA is loaded
#' library(QCA)
#'
#' # using an object of class "qca" produced with function minimize()
#' # in package QCA
#'
#' pCVF <- minimize(CVF, outcome = "PROTEST", incl.cut = 0.8,
#'                  include = "?", use.letters = TRUE)
#'
#' factorize(pCVF)
#'
#' # using an object of class "deMorgan" produced with negate()
#' factorize(negate(pCVF))
#' }
#'
#' @keywords functions
NULL

#' @export
`factorize` <- 
function(input, snames = "", noflevels = NULL, pos = FALSE, ...) {

    # if a string, input should be DNF
    # no "()" brackets should be allowed

    # TO TEST: relation between mv and tilde

    input <- recreate(substitute(input))

    if (identical(input, character(0))) {
        return(invisible(input))
    }

    snames <- recreate(substitute(snames))

    dots <- list(...)


    scollapse <- ifelse(is.element("scollapse", names(dots)), dots$scollapse, FALSE) # internal collapse method


    `pasteit` <- function(mat, comrows, cols, comvals, snames = "", mv = FALSE, collapse = "*", curly = FALSE) {

        if (!missing(cols)) {
            temp <- mat[comrows, -cols, drop = FALSE]

            if (mv) {
                cf <- paste(colnames(mat)[cols], ifelse(curly, "{", "["), comvals, ifelse(curly, "}", "]"), sep = "")
                rowsf <- lapply(seq(nrow(temp)), function(x) {
                    fname <- colnames(temp)
                    x <- temp[x, ]
                    return(paste(fname, ifelse(curly, "{", "["), x, ifelse(curly, "}", "]"), sep = "")[x >= 0])
                })
            }
            else {
                for (i in seq(length(cols))) {
                    if (comvals[i] == 0) {
                        colnames(mat)[cols[i]] <- paste("~", colnames(mat)[cols[i]], sep = "")
                    }
                }

                cf <- colnames(mat)[cols]

                rowsf <- lapply(seq(nrow(temp)), function(x) {
                    x <- temp[x, ]
                    nms <- names(x)
                    if (!is.null(nms)) {
                        nms[x == 0] <- paste("~", (nms[x == 0]), sep = "")
                        return(nms[x >= 0])
                    }
                })

            }


            # print(list(mat, cf, rowsf))
            # print("####################")


            trowsf <- table(unlist(rowsf))
            if (any(trowsf == length(rowsf))) {
                c2 <- names(trowsf)[trowsf == length(rowsf)]
                cf <- c(cf, c2[c2 != ""])
                rowsf <- lapply(rowsf, setdiff, c2)
            }

            rowsf <- sapply(rowsf, paste, collapse = collapse)

            # rowsf[rowsf == ""] <- 1
            rowsf <- unique(setdiff(rowsf, ""))


            # to eliminate situations such as "c + C"
            if (all(nchar(unique(notilde(rowsf))) == 1)) {
                tblchar <- table(notilde(rowsf))
                if (any(tblchar > 1)) {
                    for (ch in names(tblchar)[tblchar > 1]) {
                        rowsf <- rowsf[-which(notilde(rowsf) == ch)]
                    }
                }
            }

            rowsf <- paste(rowsf, collapse = " + ")
            
            cf <- paste(cf[order(match(gsub("[^A-Za-z]", "", cf), snames))], collapse = collapse)
            pasted <- paste(cf, rowsf, sep = "@")

        }
        else {
            if (mv) {
                pasted <- paste(sapply(seq(nrow(mat)), function(x) {
                    x <- mat[x, ]
                    paste(paste(names(x), ifelse(curly, "{", "["), x, ifelse(curly, "}", "]"), sep = "")[x >= 0], collapse = "*")
                }), collapse = " + ")
            }
            else {
                pasted <- paste(sapply(seq(nrow(mat)), function(x) {
                    colns <- colnames(mat)
                    colns[mat[x, ] == 0] <- paste("~", colns[mat[x, ] == 0], sep = "")
                    return(paste(colns[mat[x, ] >= 0], collapse = collapse))
                }), collapse = " + ")
            }
        }

        return(pasted)
    }


    `getFacts` <- function(mat, snames = "", mv = FALSE, collapse = "*", curly = FALSE,
        ids = seq_len(nrow(mat)), cache = new.env(parent = emptyenv())) {

        cfound <- FALSE
        result <- list()

        # A shared projection can use only columns with a repeated literal.
        shared <- which(vapply(seq_len(ncol(mat)), function(j) {
            x <- mat[, j]
            anyDuplicated(x[x >= 0]) > 0L
        }, logical(1)))
        for (cc in seq_along(shared)) {
            allcols <- combnk(length(shared), cc)
            for (cols in seq_len(ncol(allcols))) {
                selected <- shared[allcols[, cols]]
                temp <- mat[, selected, drop = FALSE]
                valid <- which(rowSums(temp < 0) == 0L)
                if (length(valid) > 1L) {
                    # Translated literals are level codes or comma-separated levels.
                    if (length(selected) == 1L) {
                        key <- temp[valid, 1L]
                    }
                    else {
                        projected <- lapply(seq_along(selected), function(j) temp[valid, j])
                        key <- do.call(paste, c(projected, sep = "\r"))
                    }
                    groups <- split(valid, match(key, unique(key)))
                    for (group in groups[lengths(groups) > 1L]) {
                        rows <- is.element(seq_len(nrow(mat)), group)
                        cfound <- TRUE
                        pasted <- pasteit(mat = mat,
                            comrows = rows,
                            cols = selected,
                            comvals = unname(temp[group[1L], ]),
                            snames = snames,
                            mv = mv,
                            collapse = collapse,
                            curly = curly)

                        if (length(group) < nrow(mat)) {
                            remaining <- ids[!rows]
                            key <- paste(remaining, collapse = ",")
                            if (is.null(cache[[key]])) {
                                cache[[key]] <- Recall(mat[!rows, , drop = FALSE],
                                    snames = snames, mv = mv, collapse = collapse,
                                    ids = remaining, cache = cache)
                            }
                            result[[length(result) + 1L]] <- cache[[key]]
                            names(result)[length(result)] <- pasted
                        }
                        else {
                            result <- list(NA)
                            names(result) <- pasted
                        }
                    }
                }
            }
        }

        if (!cfound) {
            result <- list(NA)
            names(result) <- pasteit(mat = mat, snames = snames, mv = mv, collapse = collapse, curly = curly)
        }

        return(result)
    }


    `getSol` <- function(sol, pos = FALSE, noflevels = NULL, snames = "", mv = FALSE, collapse = "*", curly = FALSE) {
        formatted <- new.env(parent = emptyenv())

        sol <- lapply(sol, function(x) {
            x <- strsplit(gsub("@1 \\+ 1", "", x), split = "@", fixed = TRUE)
            x <- lapply(x, function(x) {
                for (i in seq_along(x)) {
                    xi <- strsplit(x[i], " + ", fixed = TRUE)[[1L]]
                    for (j in seq_along(xi)) {
                        term <- xi[j]
                        if (is.null(formatted[[term]])) {
                            formatted[[term]] <- pasteit(
                                translate(term, snames = snames),
                                snames = snames, mv = mv, collapse = collapse, curly = curly
                            )
                        }
                        xi[j] <- formatted[[term]]
                    }
                    x[i] <- paste(xi, collapse = " + ")
                }
                return(x)
            })

            if (pos) {

                tbl <- table(unlist(x))

                if (any(tbl > 1)) {
                    tbl <- names(tbl)[tbl > 1]
                    checked <- logical(length(x))
                    common <- vector(mode = "list", length(tbl))
                    names(common) <- tbl
                    for (i in seq(length(tbl))) {
                        for (j in seq(length(x))) {
                            if (!checked[j]) {
                                if (any(x[[j]] == tbl[i])) {
                                    common[[i]] <- c(common[[i]], setdiff(x[[j]], tbl[i]))
                                    checked[j] <- TRUE
                                }
                            }
                        }
                        common[[i]] <- sort(common[[i]])
                    }

                    common <- paste(as.vector(sapply(seq(length(common)), function(x) {
                        sort(c(paste("(", paste(common[[x]], collapse = " + "), ")", sep = ""),
                               paste("(", paste(tbl[x], collapse = " + "), ")", sep = "")))
                    })), collapse = collapse)


                    x <- x[!checked]
                    if (length(x) > 0) {
                        common <- paste(c(common, sapply(x[order(match(gsub("[^A-Za-z]", "", x), snames))], paste, collapse = collapse)), collapse = " + ")
                    }
                    return(common)
                }
                else {
                    x <- sort(sapply(x, function(y) {
                        if (length(y) == 1) {
                            return(y)
                        }
                        paste(y[1], collapse, "(", y[2], ")", sep = "")
                    }))
                }
            }
            else {
                x <- sapply(x, function(y) {
                    if (length(y) == 1) {
                        return(y)
                    }
                    # print(list(y[2], snames = snames, noflevels = noflevels, scollapse = identical(collapse, "*")))
                    res <- simplify(y[2], snames = snames, noflevels = noflevels, scollapse = identical(collapse, "*"))

                    ### probably unnecessary hack to allow package admisc being checked without package QCA
                    if (identical(res, character(0))) {
                        # it means package QCA is not present, or not the right version
                        return(res)
                    }
                    ###

                    if (res == "") {
                        return(y[1])
                    }
                    paste(y[1], collapse, "(", res, ")", sep = "")
                })

                ### continuing the hack above until the end of getSol()
                if (any(unlist(lapply(x, length)) == 0)) {
                    return(character(0))
                }
                ### 

                x <- sort(x)
            }
            return(x)
        })

        ### continuing the hack above until the end of getSol()
        if (any(unlist(lapply(sol, length)) == 0)) {
            return(character(0))
        }
        ###

        sol <- unlist(lapply(unique(sol), function(x) {
            paste(x, collapse = " + ")
        }))

        return(sol)
    }


    `factorizeit` <- function(x, pos = FALSE, noflevels = NULL, snames = "", mv = FALSE, curly = FALSE) {
        if (grepl("[(|)]", x)) {
            x <- expandBrackets(x, snames = snames, noflevels = noflevels)
        }

        trexp <- translate(x, snames = snames, noflevels = noflevels)
        snames <- colnames(trexp)

        collapse <- ifelse(any(nchar(snames) > 1) | mv | scollapse | grepl("[*]", x), "*", "")

        facts <- names(unlist(getFacts(mat = trexp, snames = snames, mv = mv, collapse = collapse, curly = curly)))
        facts <- strsplit(facts, ".", fixed = TRUE)
        facts <- unique(lapply(facts, sort))

        # return(list(sol = facts, pos = pos, noflevels = noflevels, snames = snames, mv = mv, collapse = collapse))
        getSol(facts, pos = pos, noflevels = noflevels, snames = snames, mv = mv, collapse = collapse, curly = curly)

    }


    isol <- NULL

    if (methods::is(input, "QCA_min")) {

        noflevels <- input$tt$noflevels
        snames <- input$tt$options$conditions

        if (input$options$use.letters) {
            snames <- LETTERS[seq(length(snames))]
        }


        if (is.element("i.sol", names(input))) {

            elengths <- unlist(lapply(input$i.sol, function(x) length(x$solution)))
            isol <- paste(rep(names(input$i.sol), each = elengths), unlist(lapply(elengths, seq)), sep = "-")
            
            input <- unlist(lapply(input$i.sol, function(x) {
                lapply(x$solution, paste, collapse = " + ")
            }))

        }
        else {

            input <- unlist(lapply(input$solution, paste, collapse = " + "))

        }
    }
    else if (methods::is(input, "admisc_deMorgan")) {

        if (any(names(attributes(input)) == "snames")) {
            snames <- attr(input, "snames")
        }

        if (is.list(input)) {
            input <- unlist(input)
        }

    }
    else if (methods::is(input, "admisc_simplify")) {
        if (any(names(attributes(input)) == "snames")) {
            snames <- attr(input, "snames")
        }
    }


    if (is.character(input)) {

        if (!identical(snames, "")) {
            snames <- splitstr(snames)
        }

        mv <- any(grepl("\\[|\\{", unlist(input)))
        curly <- any(grepl("\\{", unlist(input)))

        # return(list(input = input, pos = pos, snames = snames, noflevels = noflevels, mv = mv, curly = curly))
        result <- lapply(input, function(x) {
            factorizeit(x, pos = pos, snames = snames, noflevels = noflevels, mv = mv, curly = curly)
        })

        names(result) <- unname(input)


        if (!identical(snames, "")) {
            attr(result, "snames") <- snames
        }

        if (!is.null(isol)) {
            attr(result, "isol") <- isol
        }

        return(classify(result, "admisc_factorize"))
    }

}
