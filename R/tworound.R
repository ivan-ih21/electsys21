################################################################################
#' Two-Round System (runoff) election
#'
#' Runs a Two-Round System election. In the first round each voter's top
#' preference is counted; if a candidate wins more than 50% of the valid votes
#' they are elected outright. Otherwise the top two candidates advance to a
#' second round, where each voter's preference between the two finalists is
#' counted and the finalist with the most votes wins. The majority threshold is
#' strictly greater than 50%.
#'
#' @inheritParams voting-params
#' @param ties Character string giving the tie-breaking rule applied when
#'   several candidates are tied for a winning position. One of `"random"` (the
#'   default; pick one tied candidate at random), `"lexicographic"` (pick the
#'   alphabetically first) or `"all"` (return all tied candidates).
#'
#' @return An object of class `"tworound_result"`, a list with elements:
#'   `round1` (a list with the first-round `summary` data frame and `n_valid`
#'   vote count), `round2` (a list with the second-round `summary` and
#'   `n_valid`, or `NULL` when the election is decided in round 1),
#'   `finalists` (the candidate name(s) advancing to round 2, or
#'   `character(0)`), `winners` (the winning candidate name(s)), `n_voters`,
#'   `n_candidates`, and `method` (a list recording `type`, `ties`, and
#'   `tworound`, a logical flag for whether a second round was held).
#'   If `return_ranks = TRUE`, the derived ranking matrix is also attached as
#'   `$ranks`. Print the object or call [summary()] on it for a formatted
#'   results table.
#'
#' @seealso [fptp()], [irv()], [borda()]
#'
#' @examples
#' ranks <- gen_ranks(n_voters = 30, n_candidates = 4, seed = 1)
#' tworound(ranks)
#'
#' utilities <- gen_utilities(n_voters = 30, n_candidates = 4, seed = 1)
#' tworound(utilities, type = "utility", ties = "lexicographic")
#'
#' @export
tworound <- function(
  x,
  type = c("auto", "rank", "utility", "approval"),
  ties = c("random", "lexicographic", "all"),
  return_ranks = FALSE
  ) {

  #-----------------------------------------------------------------------------
  # Argument matching
  type <- match.arg(type)
  ties <- match.arg(ties)
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Input preparation and validation
  x <- prepare_ballots(x)
  n_voters     <- nrow(x)
  n_candidates <- ncol(x)
  cand_names   <- colnames(x)
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Input type inference
  inferred_type <- switch(type,
    auto = {
      if (is.logical(x)) "approval"
      else if (is_binary_matrix(x)) "approval"
      else if (is_ranking_matrix(x)) "rank"
      else "utility"
    },
    rank = "rank",
    utility = "utility",
    approval = "approval"
  )
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Build ranking matrix
  ranks <- build_ranks(x, inferred_type, context = "tworound")
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # First preferences (Round 1)
  first_choice_idx <- apply(ranks, 1L, function(row) {
    valid <- which(!is.na(row) & row > 0)
    if (!length(valid)) return(NA_integer_)
    valid[which.min(row[valid])]
  })

  valid_voters_r1 <- which(!is.na(first_choice_idx))
  n_valid_r1 <- length(valid_voters_r1)
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Early return when no valid first choices
  if (n_valid_r1 == 0L) {
    summary_r1 <- data.frame(
      candidate = factor(cand_names, levels = cand_names, ordered = TRUE),
      votes = integer(n_candidates),
      percentage = rep(0, n_candidates),
      stringsAsFactors = FALSE
    )
    out <- list(
      round1 = list(summary = summary_r1, n_valid = 0L),
      round2 = NULL,
      finalists = character(0),
      winners = character(0),
      n_voters = n_voters,
      n_candidates = n_candidates,
      method = list(type = inferred_type, ties = ties, tworound = FALSE)
    )
    if (isTRUE(return_ranks)) out$ranks <- ranks
    class(out) <- "tworound_result"
    return(out)
  }
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  vote_names_r1 <- if (n_valid_r1) {
    cand_names[first_choice_idx[valid_voters_r1]]
  } else {
    character(0)
  }

  vote_counts_r1 <- table(factor(vote_names_r1, levels = cand_names))

  percentage_r1 <- if (n_valid_r1) {
    as.numeric(vote_counts_r1) / n_valid_r1 * 100
  } else {
    rep(0, n_candidates)
  }

  ord_r1 <- order(as.integer(vote_counts_r1), decreasing = TRUE, method = "radix")
  ranks_by_votes_r1 <- rank(-as.integer(vote_counts_r1), ties.method = "min")[ord_r1]

  df_r1 <- data.frame(
    candidate = factor(names(vote_counts_r1)[ord_r1], levels = names(vote_counts_r1)[ord_r1], ordered = TRUE),
    vote = as.integer(vote_counts_r1)[ord_r1],
    percentage = percentage_r1[ord_r1],
    rank = as.integer(ranks_by_votes_r1),
    stringsAsFactors = FALSE
  )
  rownames(df_r1) <- NULL
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Check for majority (>50% of valid votes) in round 1
  has_majority_r1 <- n_valid_r1 > 0 && max(percentage_r1, na.rm = TRUE) > 50
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Select finalists (if round 2 is needed)
  pick_finalists <- function(counts, ties, names_vec) {
    v <- as.integer(counts)
    # Indices of candidates with maximum votes (1st place)
    top1_val <- max(v)
    top1_idx <- which(v == top1_val)

    if (length(top1_idx) >= 2) {
      # Tie for first place
      if (ties == "random") {
        finalists_idx <- sample(top1_idx, min(2L, length(top1_idx)))
      } else if (ties == "lexicographic") {
        finalists_idx <- top1_idx[order(names_vec[top1_idx])][seq_len(min(2L, length(top1_idx)))]
      } else { # ties = "all"
        finalists_idx <- top1_idx
      }
      return(finalists_idx)
    }

    # Unique leader -> need to select second place
    leader_idx <- top1_idx
    v_2 <- v
    v_2[leader_idx] <- -Inf
    second_val <- max(v_2)
    if (!is.finite(second_val)) {
      # Only one candidate exists
      return(leader_idx)
    }
    second_idx <- which(v == second_val)

    if (length(second_idx) == 1) {
      finalists_idx <- c(leader_idx, second_idx)
    } else {
      # Tie for second place
      if (ties == "random") {
        finalists_idx <- c(leader_idx, sample(second_idx, 1L))
      } else if (ties == "lexicographic") {
        finalists_idx <- c(leader_idx, second_idx[order(names_vec[second_idx])][1L])
      } else { # ties == "all"
        finalists_idx <- c(leader_idx, second_idx)
      }
    }
    unique(finalists_idx)
  }
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # If no run-off is needed: declare winner from round 1
  if (has_majority_r1) {
    max_votes <- max(as.integer(vote_counts_r1))
    top_idx <- which(as.integer(vote_counts_r1) == max_votes)
    top_names <- names(vote_counts_r1)[top_idx]
    winners <- resolve_ties(top_names, ties)

    # Output assembly
    out <- list(
      round1 = list(
        summary = df_r1,
        n_valid = n_valid_r1
      ),
      round2 = NULL,
      finalists = character(0),
      winners = winners,
      n_voters = n_voters,
      n_candidates = n_candidates,
      method = list(type = inferred_type, ties = ties, tworound = FALSE)
    )

    if (isTRUE(return_ranks)) out$ranks <- ranks
    class(out) <- "tworound_result"
    return(out)
  }
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Second round: determine finalists (possibly >2 if ties == "all")
  finalists_idx <- pick_finalists(vote_counts_r1, ties = ties, names_vec = cand_names)
  finalists <- cand_names[finalists_idx]

  if (length(finalists) > 2L) {
    warning(sprintf("Tie produced %d finalists instead of 2.", length(finalists)))
  }

  # Restrict ranks matrix to finalists
  ranks_r2 <- as.matrix(ranks[ , finalists, drop = FALSE])

  # For each voter, pick best among finalists
  choice_r2_idx <- apply(ranks_r2, 1L, function(row) {
    valid <- which(!is.na(row) & row > 0)
    if (!length(valid)) return(NA_integer_)
    valid[which.min(row[valid])]
  })
  valid_voters_r2 <- which(!is.na(choice_r2_idx))
  n_valid_r2 <- length(valid_voters_r2)

  vote_names_r2 <- if (n_valid_r2) {
    finalists[choice_r2_idx[valid_voters_r2]]
  } else {
    character(0)
  }

  vote_counts_r2 <- table(factor(vote_names_r2, levels = finalists))
  percentage_r2 <- if (n_valid_r2) {
    as.numeric(vote_counts_r2) / n_valid_r2 * 100
  }
  else {
    rep(0, length(finalists))
  }

  ord_r2 <- order(as.integer(vote_counts_r2), decreasing = TRUE, method = "radix")
  ranks_by_votes_r2 <- rank(-as.integer(vote_counts_r2), ties.method = "min")[ord_r2]

  df_r2 <- data.frame(
    candidate = factor(names(vote_counts_r2)[ord_r2], levels = names(vote_counts_r2)[ord_r2], ordered = TRUE),
    vote = as.integer(vote_counts_r2)[ord_r2],
    percentage = percentage_r2[ord_r2],
    rank = as.integer(ranks_by_votes_r2),
    stringsAsFactors = FALSE
  )
  rownames(df_r2) <- NULL
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Winner(s) of round 2
  max_r2 <- if (length(vote_counts_r2)) {
    max(as.integer(vote_counts_r2))
  } else {
    -Inf
  }
  top2_idx <- which(as.integer(vote_counts_r2) == max_r2)
  top2_names <- names(vote_counts_r2)[top2_idx]
  winners <- resolve_ties(top2_names, ties)
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Output assembly
  out <- list(
    round1 = list(
      summary = df_r1,
      n_valid = n_valid_r1
    ),
    round2 = list(
      summary = df_r2,
      n_valid = n_valid_r2
    ),
    finalists = finalists,
    winners = winners,
    n_voters = n_voters,
    n_candidates = n_candidates,
    method = list(type = inferred_type, ties = ties, tworound = TRUE)
  )
  if (isTRUE(return_ranks)) {
    out$ranks <- ranks
  }

  class(out) <- "tworound_result"
  out
  #-----------------------------------------------------------------------------
}
################################################################################

################################################################################
# Printer for tworound_result
#' @export
print.tworound_result <- function(x, digits = 1, ...) {
  stopifnot(inherits(x, "tworound_result"))
  .tworound_pretty_print(x, digits = digits)
  invisible(x)
}
################################################################################

################################################################################
# Summary for tworound_result
#' @export
summary.tworound_result <- function(object, digits = 1, ...) {
  stopifnot(inherits(object, "tworound_result"))
  .tworound_pretty_print(object, digits = digits, title = "Two-Round System")
  invisible(object)
}
################################################################################

################################################################################
# Internal formatter
#' @noRd
.tworound_pretty_print <- function(x, digits = 1, title = "Two-Round System") {

  #-----------------------------------------------------------------------------
  # Round table cells (fptp style)
  round_cells <- function(df, n_valid, marked_names) {
    if (is.null(df) || nrow(df) == 0) {
      return(list(body = matrix(character(0), ncol = 6L), footer = NULL))
    }
    candidate <- as.character(df$candidate)
    idx <- seq_len(.complete_rows(candidate, df$vote, df$percentage, df$rank))
    body <- cbind(
      as.character(idx),
      candidate[idx],
      .fmt_int(df$vote[idx]),
      .fmt_pct(df$percentage[idx], digits),
      .fmt_int(df$rank[idx]),
      .winner_mark(candidate[idx] %in% marked_names)
    )
    footer <- matrix(c("", "TOTAL", .fmt_int(n_valid),
                       .fmt_pct(sum(df$percentage), digits), "", ""),
                     nrow = 1L)
    list(body = body, footer = footer)
  }
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Total numbers
  n_valid_r1 <- x$round1$n_valid
  n_total <- if (!is.null(x$n_voters)) x$n_voters else n_valid_r1
  n_cand <- if (!is.null(x$n_candidates)) x$n_candidates else 0L
  has_r2 <- isTRUE(x$method$tworound)
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Settings
  settings <- list(
    Votes      = sprintf("%d/%d valid", n_valid_r1, n_total),
    Candidates = n_cand,
    Type       = x$method$type,
    Ties       = x$method$ties,
    Runoff     = if (has_r2) "yes" else "no"
  )
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Round cells
  finalists_names <- if (!is.null(x$finalists)) x$finalists else character(0)
  r1 <- round_cells(x$round1$summary, n_valid_r1,
                    if (has_r2) finalists_names else x$winners)
  show_r2 <- has_r2 && !is.null(x$round2)
  r2 <- if (show_r2) {
    round_cells(x$round2$summary, x$round2$n_valid, x$winners)
  } else {
    NULL
  }
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Sections share column widths so that both rounds line up
  header_r1 <- c("#", "Candidate", "Votes", "%", "Rank",
                 if (has_r2) "Finalist" else "Winner")
  header_r2 <- c("#", "Candidate", "Votes", "%", "Rank", "Winner")
  align     <- c("r", "l", "r", "r", "r", "l")
  widths    <- .table_widths(header_r1, r1$body, r1$footer,
                             r2$body, r2$footer)
  if (show_r2) widths <- pmax(widths, .table_widths(header_r2))

  sections <- list(table_section(
    header  = header_r1, body = r1$body, align = align, footer = r1$footer,
    widths  = widths,
    caption = paste0("Round 1", if (!has_r2) " (decisive)" else ""),
    empty   = "No valid votes."
  ))
  if (show_r2) {
    sections[[2L]] <- table_section(
      header  = header_r2, body = r2$body, align = align, footer = r2$footer,
      widths  = widths,
      caption = paste0("Round 2  |  Finalists: ",
                       paste(x$finalists, collapse = ", ")),
      empty   = "No valid votes."
    )
  }
  #-----------------------------------------------------------------------------

  #-----------------------------------------------------------------------------
  # Render
  print_result_frame(
    title    = title,
    settings = settings,
    sections = sections,
    closing  = paste0("Winner(s): ", paste(x$winners, collapse = ", "))
  )
  #-----------------------------------------------------------------------------
}
################################################################################
