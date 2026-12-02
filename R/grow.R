grow_children <- function(parents, id_screening) {
  d_new <- ncol(parents) + 1L

  pieces <- lapply(seq_len(nrow(parents)), function(i) {
    parent  <- parents[i, ]
    addable <- setdiff(id_screening, parent)
    if (length(addable) == 0L) return(NULL)
    cbind(matrix(parent, nrow = length(addable), ncol = length(parent),
                 byrow = TRUE),
          addable)
  })
  pieces <- pieces[!vapply(pieces, is.null, logical(1))]
  if (length(pieces) == 0L) {
    return(matrix(integer(0), nrow = 0, ncol = d_new))
  }

  children <- do.call(rbind, pieces)
  children <- t(apply(children, 1, sort))           # canonical: sort each row
  children <- unique(children)                      # remove duplicate subsets
  children <- children[do.call(order, as.data.frame(children)), , drop = FALSE]
  storage.mode(children) <- "integer"
  dimnames(children) <- NULL
  children
}

cap_candidates <- function(children, m) {
  if (nrow(children) <= m) return(children)
  keep <- sort(sample.int(nrow(children), size = m, replace = FALSE))
  children[keep, , drop = FALSE]
}
