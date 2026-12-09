#' RLCS Hyper-parameters preparatioin
#'
#' Generates an object of Hyperparameters required to run RLCS training.
#' All parameters have a default, although it is recommended each parameter is
#' reviewed and set depending on the use-case
#'
#' @field wildcard_prob numeric. Probability of a matching rule to set wildcards
#' instead of fixed bits.
#' @field rd_trigger numeric. When to trigger Genetic Algorithm.
#' The smaller this number, the more often new rules are generated
#' @field mutation_probability numeric. For each new rule generated, what's the
#' probability of each bit to be mutated.
#' @field parents_selection_mode character. Defaults to tournament. Only valid method right now.
#' @field tournament_pressure numeric.
#' @field n_epochs numeric. Must be a multiple of deletion trigger!!
#' @field deletion_trigger numeric.
#' @field deletion_threshold numeric. Accuracy threshold at which subsumption keeps rules.
#' @field max_pop_size numeric. Max number of rules that survive deletion.
#' @field specify numeric.
#' @field max_encoding_bits numeric. If 0, no encoding, assume pre-encoded input data. Otherwise, integer value in 1..6 range.
#' @field keep_min_experience logical.
#' @field ucs_deletion logical.
#' @field cs_subsumption logical. Whether to apply subsumption in Correct Set before GA. Defaults to FALSE.
#' @field encoding_method character.
#'
#' @returns An RLCS Object with a set of hyperparameters for LCS Training.
#' @export
#'
#' @examples
#' default_rlcs_hyperparameters <- RLCS_hyperparameters()
RLCS_hyperparameters <- setRefClass(
  Class = "RLCS_hyperparameters",
  fields = list(wildcard_prob = "numeric",
                rd_trigger = "numeric", mutation_probability = "numeric",
                parents_selection_mode = "character", tournament_pressure = "numeric",
                n_epochs = "numeric", deletion_trigger = "numeric",
                deletion_threshold = "numeric",
                max_pop_size = "numeric",
                specify = "numeric",
                max_encoding_bits = "numeric",
                keep_min_experience = "logical",
                ucs_deletion = "logical",
                cs_subsumption = "logical",
                encoding_method = "character"
  ),
  methods = list(
    initialize = function(wildcard_prob = 0.2,
                          rd_trigger = 25, mutation_probability = 0.05,
                          parents_selection_mode = "tournament",
                          tournament_pressure = .5,
                          n_epochs = 1000, deletion_trigger = 200,
                          deletion_threshold = 0.75,
                          max_pop_size = 10000,
                          specify = 0,
                          max_encoding_bits = 0,
                          keep_min_experience = FALSE,
                          ucs_deletion = FALSE,
                          cs_subsumption = FALSE,
                          encoding_method = "medians"
                          ) {
      ## A tryCatch here would be perfect to control for invalid input.

      is_valid_probability_number <- function(t_num) {
        # if(class(t_num) == "numeric" && t_num <= 1 && t_num >= 0)
        if(is.numeric(t_num) && t_num <= 1 && t_num >= 0)
          return(TRUE)
        FALSE
      }

      is_valid_parent_selection_mode <- function(sel_mode) {
        ## Just the one implemented thus far...
        # if(class(sel_mode) == "character" && sel_mode == "tournament")
        if(is.character(sel_mode) && sel_mode == "tournament")
          return(TRUE)
        FALSE
      }

      if(is_valid_probability_number(wildcard_prob))
        .self$wildcard_prob <- wildcard_prob

      .self$rd_trigger <- rd_trigger

      if(is_valid_probability_number(mutation_probability))
        .self$mutation_probability <- mutation_probability

      if(is_valid_parent_selection_mode(parents_selection_mode))
        .self$parents_selection_mode <- parents_selection_mode

      .self$tournament_pressure <- tournament_pressure
      .self$n_epochs <- n_epochs
      .self$deletion_trigger <- deletion_trigger
      .self$specify <- specify
      .self$max_encoding_bits <- max_encoding_bits

      if(is_valid_probability_number(deletion_threshold))
        .self$deletion_threshold <- deletion_threshold

      if(is.numeric(max_pop_size) && max_pop_size > 1 && max_pop_size < 100000) {
        .self$max_pop_size <- round(max_pop_size)
      }

      if(is.numeric(specify) && specify %in% c(0,1)) {
        .self$specify <- specify
      }
      if(is.logical(keep_min_experience)) {
        .self$keep_min_experience <- keep_min_experience
      }
      if(is.logical(ucs_deletion)) {
        .self$ucs_deletion <- ucs_deletion
      }

      if(is.logical(cs_subsumption)) {
        .self$cs_subsumption <- cs_subsumption
      }

      if(encoding_method == "decision_trees") {
        .self$encoding_method = "decision_trees"
      } else {
        .self$encoding_method = "medians"
      }
    },

    get_wildcard_prob = function() {
      .self$wildcard_prob
    },

    get_rd_trigger = function() {
      .self$rd_trigger
    },

    get_sel_mode = function() {
      .self$parents_selection_mode
    },

    get_tournament_pressure = function() {
      .self$tournament_pressure
    },

    get_mut_prob = function() {
      .self$mutation_probability
    },

    get_n_epochs = function() {
      .self$n_epochs
    },

    get_deletion_trigger = function() {
      .self$deletion_trigger
    },

    get_deletion_threshold = function() {
      .self$deletion_threshold
    },

    get_max_pop_size = function() {
      .self$max_pop_size
    },

    get_specify = function() {
      .self$specify
    },

    get_max_encoding_bits = function() {
      .self$max_encoding_bits
    },

    get_keep_min_experience = function() {
      .self$keep_min_experience
    },

    get_ucs_deletion = function() {
      .self$ucs_deletion
    },

    get_cs_subsumption = function() {
      .self$cs_subsumption
    }
  )
)
