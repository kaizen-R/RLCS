## Rosetta Stone code
## Traditional binary is not optimum
# num_strings <- sapply(0:15, \(x) paste(rev(as.numeric(intToBits(x)))[-(1:28)], collapse=""))

## There are functions out there, see GA Package, but this removes a dependency
.Gray_strings <- function(nbits=4) {
  g_s <- list()

  g_s[[1]] <- c('0','1')
  g_s[[2]] <- c('00','01', '11', '10')
  g_s[[3]] <- c('000', '001', '011', '010', '110', '111', '101', '100')
  g_s[[4]] <- c('0000', '0001', '0011', '0010','0110', '0111', '0101',
                '0100', '1100', '1101', '1111', '1110', '1010', '1011',
                '1001', '1000')
  g_s[[5]] <- c('00000', '00001', '00011', '00010', '00110', '00111',
                '00101', '00100', '01100', '01101', '01111',
                '01110', '01010', '01011', '01001', '01000', '11000',
                '11001', '11011', '11010', '11110', '11111',
                '11101', '11100', '10100', '10101', '10111', '10110',
                '10010', '10011', '10001', '10000')
  g_s[[6]] <- c('000000', '000001', '000011', '000010', '000110', '000111',
                '000101', '000100', '001100', '001101',
                '001111', '001110', '001010', '001011', '001001', '001000',
                '011000', '011001', '011011', '011010',
                '011110', '011111', '011101', '011100', '010100', '010101',
                '010111', '010110', '010010', '010011',
                '010001', '010000', '110000', '110001', '110011', '110010',
                '110110', '110111', '110101', '110100',
                '111100', '111101', '111111', '111110', '111010', '111011',
                '111001', '111000', '101000', '101001',
                '101011', '101010', '101110', '101111', '101101', '101100',
                '100100', '100101', '100111', '100110',
                '100010', '100011', '100001', '100000')

  g_s[[nbits]]
}

## TODO: Characters
## TODO: There is a problem with encoding/decoding, too much is stored,
##      and then decoding is fuzzy. Something isn't right.
#' Transforms numerical/categorical columns of a dataframe into RLCS compatible binary strings
#'
#' Transforms Numeric Columns each into 16 buckets, binary-encoded with Gray encoding.
#' THIS IS CURRENTLY Work In Progress and should not be used aside from the Iris example.
#'
#' @param input_df A dataframe with numeric or integers columns, and a "class" column
#' @param class_col The "class" column which is not to be transformed
#' @param max_bits Max number of bits allowed for variables encoding. Max is 6 bits per variable.
#' @param method Defaults to "medians". Selects how data column is to be split into ranges, therefore identifying cuts for encoding. Alternative value is "decision_trees".
#'
#' @returns a list with a vector of cut values per column, column names and assigned values per entry, per column
#' @export
#'
#' @examples
#' rlcs_iris <- rlcs_rosetta_stone(iris, class_col=5) ## NOT part of the LCS Algorithm!
#' head(rlcs_iris$model, n=3)
rlcs_rosetta_stone <- function(input_df, class_col=1, max_bits=6, method="medians") {

  input_df <- as.data.frame(input_df)

  if(max_bits > 6) {
    print("Max bits encoding: 6, reverting to that.")
    max_bits <- 6
  }

  .split_nbits <- function(input_vec) {
    if(length(input_vec) < 2) return(0) ## Only makes sense to encode if more than one value
    else if(length(input_vec) <= 2) nbits <- 1
    else if(length(input_vec) <= 4) nbits <- 2
    else if(length(input_vec) <= 8) nbits <- 3
    else if(length(input_vec) <= 16) nbits <- 4
    else if(length(input_vec) <= 32) nbits <- 5
    else nbits <- 6

    return(nbits)
  }

  .split_by_median_to_list <- function(vals_vec, nbits=NULL) {
    if(length(vals_vec) == 0) return(NULL)

    if(is.null(nbits)) nbits <- .split_nbits(unique(vals_vec))

    ## Recursion break cases:
    ## One value or no more breaking requested:
    if(nbits == 0) return(list(vec = vals_vec))

    cut_point <- median(unique(vals_vec))

    vec_1 <- vals_vec[which(vals_vec <= cut_point)]
    vec_2 <- vals_vec[which(vals_vec > cut_point)]

    return(c(.split_by_median_to_list(vec_1, nbits-1),
             list(cut_point = cut_point),
             .split_by_median_to_list(vec_2, nbits-1)))
  }

  .extract_cuts_and_sublists <- function(vals_vec, max_bits = 0) {
    if(length(vals_vec) <= 1) return(NULL)

    nbits <- .split_nbits(unique(vals_vec))
    if(max_bits > 0 && max_bits <= nbits) nbits <- max_bits

    res_sublists <- .split_by_median_to_list(vals_vec, nbits)
    res_sublists_vecs <- which(sapply(1:length(res_sublists), \(i) { (names(res_sublists[i]) == "vec") }))
    # return(list(cut_points = as.numeric(res_sublists[-res_sublists_vecs]),
    #             vecs = res_sublists[res_sublists_vecs]))
    return(as.numeric(res_sublists[-res_sublists_vecs]))
  }

  .apply_t_bin_strings <- function(orig_vals, cut_points, t_bin_strings) {

    sapply(orig_vals, \(x) {
      new_val <- t_bin_strings[1]

      x <- as.numeric(x)
      # cat('locating encoding issue...', x, cut_points, '\n')
      for(next_lim in 1:length(cut_points)) {
        if(x >= cut_points[next_lim]) new_val <- t_bin_strings[next_lim+1]
      }
      new_val
    })
  }



  ## v0.2.7: New data encoding?
  ## For information binning into binary strings?
  ## Original generated with Perplexity support:
  gray_code <- function(i, w) {
    g <- bitwXor(i, bitwShiftR(i, 1L))
    paste(rev(as.integer(intToBits(g))[1:w]), collapse = "")
  }
  ## Original generated with Perplexity support:
  tree_bin_strings <- function(x, y, n_bins = 4,
                               encoding = c("gray", "onehot", "thermometer", "binary"),
                               minbucket = 5) {
    encoding <- match.arg(encoding)
    # library(rpart)
    d <- data.frame(x = x, y = y)
    method <- if (is.factor(y) || is.character(y)) "class" else "anova"
    if (method == "class") d$y <- factor(d$y)

    fit <- rpart::rpart(y ~ x, data = d, method = method,
                 control = rpart::rpart.control(cp = 0, minbucket = minbucket,
                                         maxcompete = 0, maxsurrogate = 0,
                                         xval = 0, maxdepth = 30))
    cpt <- fit$cptable
    fit <- rpart::prune(fit, cp = cpt[max(which(cpt[, "nsplit"] <= n_bins - 1)), "CP"])

    edges <- sort(unique(fit$splits[, "index"]))
    if(length(edges) < 1) { edges <- median(x) } ## Special case where tree doesn't separate!
    k <- length(edges) + 1
    b <- findInterval(x, edges, left.open = TRUE)        # 0..k-1
    w <- max(1, ceiling(log2(k)))                        # bits needed

    strings <- switch(encoding,
                      gray        = vapply(b, gray_code, "", w = w),
                      binary      = vapply(b, function(i) paste(rev(as.integer(intToBits(i))[1:w]), collapse = ""), ""),
                      onehot      = vapply(b, function(i) { v <- rep("0", k); v[i + 1] <- "1"; paste(v, collapse = "") }, ""),
                      thermometer = vapply(b, function(i) paste0(strrep("1", i), strrep("0", k - 1 - i)), "")
    )
    list(bins = b, strings = strings, edges = edges, width = w)
  }



  t_res <- list()
  output_df <- NULL

  for(t_col in which(1:ncol(input_df) != class_col)) {
    x <- input_df[,t_col]

    if(is.factor(x)) {
      ## ACCOUNT FOR UNKNOWN VARIABLE VALUE, in case it doesn't appear in TRAIN:
      # browser()
      # x <- c(as.character(x), "ZZZZ_RLCS_UNKNOWN")
      # x <- as.factor(x)
      x <- as.numeric(as.factor(as.character(x)))
    }

    if(is.numeric(x) || is.integer(x)) {


      if(is.factor(input_df[,t_col])) { ## For factors, we don't change the approach...

        if(length(unique(x)) > (2^6-1)) stop("The Rosetta Stone functions cannot accept Factor variables with more than 63 levels right now.")
        nbits_Gray <- .split_nbits(c(unique(x), length(unique(x))+1))
        # applicable_nbits <- min(nbits_Gray, max_bits)
        applicable_nbits <- nbits_Gray ## We here assume factors cannot be reduced
        vecs_cuts <- .extract_cuts_and_sublists(c(unique(x), length(unique(x))+1), applicable_nbits)
      } else {

        nbits_Gray <- .split_nbits(unique(x))
        applicable_nbits <- min(nbits_Gray, max_bits)
        if(method == "medians") ## The original RLCS Rosetta Stone encoding approach:
          vecs_cuts <- .extract_cuts_and_sublists(unique(x), applicable_nbits)
        else if(method == "decision_trees") {
          ## for Decision Tree binning approach, we use this instead:
          res <- tree_bin_strings(x, input_df[,class_col],
                                  n_bins = 2^applicable_nbits,
                                  encoding = "gray",
                                  minbucket = 2) ## We could enforce better min_bucket, but for now...
          vecs_cuts <- res$edges
          ## Trick here. I'll need to adapt that for > 6 bits if I ever get there...
          applicable_nbits <- c(1,2,3,4,5,6)[min(which(c(2,4,8,16,32,64) >= (length(vecs_cuts)+1)))]
          # browser()
        }

      }



      t_bin_strings <- .Gray_strings(applicable_nbits)
      t_name <- paste0("rlcs_", names(input_df)[t_col])

      # if(class(input_df[,t_col]) == "factor") x <- x[1:(length(x)-1)]
      # browser()
      # Gray_vals_final_vec <- .apply_t_bin_strings(x, vecs_cuts$cut_points, t_bin_strings)
      Gray_vals_final_vec <- .apply_t_bin_strings(x, vecs_cuts, t_bin_strings)
      # browser()
      # unique_Gray_vals_final_vec <- unique(Gray_vals_final_vec)
      # unique_x <- unique(x)

      # unique_Gray_vals_final_vec <- unique_Gray_vals_final_vec[order(unique_x)]

      t_res[[length(t_res)+1]] <- list(
        # cuts = vecs_cuts$cut_points,
        cuts = vecs_cuts,
        vals = Gray_vals_final_vec, #unique_Gray_vals_final_vec,
        name = t_name,
        nbits = applicable_nbits,#nbits_Gray,
        factor_vals = ifelse(is.factor(input_df[,t_col]),
                             list(as.factor(unique(c(as.character(input_df[,t_col]), "ZZZZ_RLCS_UNKNOWN")))),
                                              NA)
      )
      # factor_vals = ifelse(class(input_df[,t_col]) == "factor", list(levels=levels(input_df[,t_col])), NA))

      if(is.null(output_df)) {
        output_df <- data.frame(Gray_vals_final_vec)
        names(output_df) <- t_name
      } else {
        output_df[,t_name] <- Gray_vals_final_vec
      }
    }

  }

  output_df$state <- sapply(1:nrow(output_df), \(row_num) {
    paste(output_df[row_num, ], collapse="")
  })

  output_df$class <- as.character(input_df[, class_col])

  list(cuts=lapply(t_res, \(x) x$cuts),
       var_names = names(output_df)[grepl("^rlcs_.*$", names(output_df))],
       model= output_df,
       orig_class_col = class_col,
       max_bits = max_bits,
       encoding_method = method, ## new in v0.2.7
       vals = lapply(t_res, \(x) x$vals),
       nbits= lapply(t_res, \(x) x$nbits),
       factor_vals = lapply(t_res, \(x) x$factor_vals))
}

## TODO: Far from elegant approach! WIP, to say the least.
#' Using a previously generated rosetta stone object, apply it to new unseen data.
#' Transforms numerical/categorical columns of a dataframe into RLCS compatible binary strings
#'
#' Transforms Numeric Columns each into 16 buckets, binary-encoded with Gray encoding.
#' THIS IS CURRENTLY Work In Progress and should not be used aside from the Iris example.
#'
#' @param input_df A dataframe with numeric or integers columns, and a "class" column
#' @param rosetta_stone_obj The previously generated RLCS Rosetta Stone object, usually for training environment
rlcs_rosetta_stone_recode <- function(input_df, rosetta_stone_obj) {

  # browser()
  class_col <- rosetta_stone_obj$orig_class_col
  max_bits <- rosetta_stone_obj$max_bits
  method <- rosetta_stone_obj$encoding_method

  input_df <- as.data.frame(input_df)

  .split_nbits <- function(input_vec) {
    if(length(input_vec) < 2) return(0) ## Only makes sense to encode if more than one value
    else if(length(input_vec) <= 2) nbits <- 1
    else if(length(input_vec) <= 4) nbits <- 2
    else if(length(input_vec) <= 8) nbits <- 3
    else if(length(input_vec) <= 16) nbits <- 4
    else if(length(input_vec) <= 32) nbits <- 5
    else nbits <- 6

    return(nbits)
  }

  .split_by_median_to_list <- function(vals_vec, nbits=NULL) {
    if(length(vals_vec) == 0) return(NULL)

    if(is.null(nbits)) nbits <- .split_nbits(unique(vals_vec))

    ## Recursion break cases:
    ## One value or no more breaking requested:
    if(nbits == 0) return(list(vec = vals_vec))

    cut_point <- median(unique(vals_vec))

    vec_1 <- vals_vec[which(vals_vec <= cut_point)]
    vec_2 <- vals_vec[which(vals_vec > cut_point)]

    return(c(.split_by_median_to_list(vec_1, nbits-1),
             list(cut_point = cut_point),
             .split_by_median_to_list(vec_2, nbits-1)))
  }

  .apply_t_bin_strings <- function(orig_vals, cut_points, t_bin_strings) {

    sapply(orig_vals, \(x) {
      new_val <- t_bin_strings[1]

      x <- as.numeric(x)
      for(next_lim in 1:length(cut_points)) {
        if(x >= cut_points[next_lim]) new_val <- t_bin_strings[next_lim+1]
      }
      new_val
    })
  }



  ## v0.2.7: New data encoding?
  ## For information binning into binary strings?
  ## Original generated with Perplexity support:
  gray_code <- function(i, w) {
    g <- bitwXor(i, bitwShiftR(i, 1L))
    paste(rev(as.integer(intToBits(g))[1:w]), collapse = "")
  }
  ## Original generated with Perplexity support:
  tree_bin_strings <- function(x, y, n_bins = 4,
                               encoding = c("gray", "onehot", "thermometer", "binary"),
                               minbucket = 5) {
    encoding <- match.arg(encoding)
    # library(rpart)
    d <- data.frame(x = x, y = y)
    method <- if (is.factor(y) || is.character(y)) "class" else "anova"
    if (method == "class") d$y <- factor(d$y)

    fit <- rpart::rpart(y ~ x, data = d, method = method,
                 control = rpart::rpart.control(cp = 0, minbucket = minbucket,
                                         maxcompete = 0, maxsurrogate = 0,
                                         xval = 0, maxdepth = 30))
    cpt <- fit$cptable
    fit <- rpart::prune(fit, cp = cpt[max(which(cpt[, "nsplit"] <= n_bins - 1)), "CP"])

    edges <- sort(unique(fit$splits[, "index"]))
    k <- length(edges) + 1
    b <- findInterval(x, edges, left.open = TRUE)        # 0..k-1
    w <- max(1, ceiling(log2(k)))                        # bits needed

    strings <- switch(encoding,
                      gray        = vapply(b, gray_code, "", w = w),
                      binary      = vapply(b, function(i) paste(rev(as.integer(intToBits(i))[1:w]), collapse = ""), ""),
                      onehot      = vapply(b, function(i) { v <- rep("0", k); v[i + 1] <- "1"; paste(v, collapse = "") }, ""),
                      thermometer = vapply(b, function(i) paste0(strrep("1", i), strrep("0", k - 1 - i)), "")
    )
    list(bins = b, strings = strings, edges = edges, width = w)
  }



  t_res <- list()
  output_df <- NULL

  # browser()
  unclassed_df <- input_df[, -class_col]

  for(t_col in 1:ncol(unclassed_df)) {
    x <- unclassed_df[,t_col]

    if(is.factor(x)) {
      # browser()
      unclassed_df[, t_col] <- as.factor(ifelse(x %in% rosetta_stone_obj$factor_vals[[t_col]][[1]],
                                                as.character(x),
                                                'ZZZZ_RLCS_UNKNOWN'))
      x <- as.numeric(unclassed_df[, t_col])
    }

    if(is.numeric(x) | is.integer(x) ) {

      nbits_Gray <- rosetta_stone_obj$nbits[[t_col]][[1]]

      t_bin_strings <- .Gray_strings(nbits_Gray)
      t_name <- paste0("rlcs_", names(unclassed_df)[t_col])

      ## Key here is to re-use training Cut Points:
      Gray_vals_final_vec <- .apply_t_bin_strings(x, rosetta_stone_obj$cuts[t_col][[1]], t_bin_strings)

      t_res[[length(t_res)+1]] <- list(
        cuts = rosetta_stone_obj$cuts[t_col][[1]],
        vals = Gray_vals_final_vec, #unique_Gray_vals_final_vec,
        name = t_name,
        # nbits = min(nbits_Gray, max_bits),#nbits_Gray,
        nbits = nbits_Gray,
        factor_vals = ifelse(is.factor(unclassed_df[,t_col]), list(unclassed_df[, t_col]), NA)
      )

      if(is.null(output_df)) {
        output_df <- data.frame(Gray_vals_final_vec)
        names(output_df) <- t_name
      } else {
        output_df[,t_name] <- Gray_vals_final_vec
      }
    }

  }

  output_df$state <- sapply(1:nrow(output_df), \(row_num) {
    paste(output_df[row_num, ], collapse="")
  })

  output_df$class <- as.character(input_df[, class_col])

  list(cuts=lapply(t_res, \(x) x$cuts),
       var_names = names(output_df)[grepl("^rlcs_.*$", names(output_df))],
       model= output_df,
       vals = lapply(t_res, \(x) x$vals),
       nbits= lapply(t_res, \(x) x$nbits),
       factor_vals = lapply(t_res, \(x) x$factor_vals))
}

#' To facilitate reading a rule in a decoded format. UNDER REVIEW!
#'
#' Rosetta Stone encodes numerical data into binary strings for compatibility
#' with RLCS. This helper function helps decode the generated model.
#'
#' @param rlcs_model An RLCS model
#' @param rule_id which rule of the RLCS to decode
#' @param rosetta_stone_obj A list previously generated by rlcs_rosetta_stone()
#'
#' @export
#'
rlcs_rosetta_decode_rule <- function(rlcs_model, rule_id, rosetta_stone_obj) {
  these_2_match <- function(x_fixed, y_rule) {
    x1 <- strsplit(x_fixed,"")[[1]]
    y1 <- strsplit(y_rule,"")[[1]]
    if(length(x1) != length(y1)) return(FALSE)
    for(i in 1:length(y1)) {
      if(y1[i] %in% c("0", "1") && y1[i] == x1[i]) next
      if(y1[i] == "#") next
      return(FALSE)
    }
    return(TRUE)
  }

  rule_cond <- rlcs_model$condition_strings[rule_id]
  rule_action <- rlcs_model$actions[rule_id]
  print(paste("Rule Condition String:", rule_cond, " and action:", rule_action))

  tncols <- length(rosetta_stone_obj$nbits)
  total_bits_covered <- 0
  tbits <- strsplit(rule_cond, "")[[1]]

  for(i in 1:length(rosetta_stone_obj$nbits)) {
    tnbits <- rosetta_stone_obj$nbits[[i]]
    tbits_tcol <- tbits[(total_bits_covered+1):(total_bits_covered + tnbits)]

    total_bits_covered <- total_bits_covered + tnbits
    .Gray_strings <- .Gray_strings(tnbits)


    t_cuts <- rosetta_stone_obj$cuts[[i]]

    candidates <- .Gray_strings
    candidates_pos <- 1:length(candidates)
    # browser()
    for(j in 1:tnbits) {
      # cat(j, tbits_tcol, total_bits_covered, '\n')

      if(tbits_tcol[j] == 1) {
        t_pointers <- which(sapply(candidates, \(x) {
          strsplit(x, "")[[1]][j] == 1
        }))
        candidates_pos <- candidates_pos[t_pointers]
        candidates <- candidates[t_pointers]
      }

      if(tbits_tcol[j] == 0) {
        t_pointers <- which(sapply(candidates, \(x) {
          strsplit(x, "")[[1]][j] == 0
        }))
        candidates_pos <- candidates_pos[t_pointers]
        candidates <- candidates[t_pointers]
      }

    }

    if(length(candidates) == 2^tnbits) {
      # print(paste(rosetta_stone_obj$var_names[i], "can take any value"))
    } else {

      cat("AND ")

      if(is.na(rosetta_stone_obj$factor_vals[[i]])) {
        cat(paste(rosetta_stone_obj$var_names[i], ":"))
        candidates_between_res_set <- list()
        for(x in candidates_pos) {
          if(x == 1) {
            candidates_between_res_set[length(candidates_between_res_set)+1] <- paste("less than:", t_cuts[1])
          }
          if(x == 2^tnbits) {
            candidates_between_res_set[length(candidates_between_res_set)+1] <- paste("greater than:", t_cuts[2^tnbits-1])
          }
          if(1 < x && x < 2^tnbits) {
            candidates_between_res_set[length(candidates_between_res_set)+1] <- list(c(t_cuts[x-1], t_cuts[x]))
          }
        }
        # sapply(candidates_pos, \(x) {
        #   if(x == 1) {
        #     candidates_between_res_set[length(candidates_between_res_set)+1] <<- paste("less than:", t_cuts[1])
        #   }
        #   if(x == 2^tnbits) {
        #     candidates_between_res_set[length(candidates_between_res_set)+1] <<- paste("greater than:", t_cuts[2^tnbits-1])
        #   }
        #   if(1 < x && x < 2^tnbits) {
        #     candidates_between_res_set[length(candidates_between_res_set)+1] <<- list(c(t_cuts[x-1], t_cuts[x]))
        #   }
        # })

        ## First value a less than?
        if(length(candidates_between_res_set[[1]]) == 1)
          cat(candidates_between_res_set[[1]], '\n')

        # print(candidates_between_res_set)
        candidate_ranges <- candidates_between_res_set[which(sapply(candidates_between_res_set, \(x) {
          ifelse(length(x) > 1 && !is.na(x[1]), T, F)
          }))]

        # print(candidate_ranges)
        if(length(candidate_ranges) == 1) {
          cat(paste("Values in range:", paste(candidate_ranges[[1]], collapse="-")), '\n')
        }

        if(length(candidate_ranges) > 1) {
          t_streak <- 0 ## Start with a new streak

          for(j in 2:length(candidate_ranges)) {
            former_item <- candidate_ranges[[j-1]]
            current_item <- candidate_ranges[[j]]

            # print(former_item[2])
            # print(candidate_ranges[[j]])
            # print(current_item[1])

            if(t_streak == 0) {
              cat(paste("Start range:", former_item[1]))
              t_streak <- 1
            }

            if(t_streak == 1) {


              ## In streak, but not consecutive identical, print end
              if(former_item[2] != current_item[1]) {
                cat(paste(" - End range:", former_item[2], '\n'))
                t_streak <- 0 ## And reset streak, move onto next
              }
              ## In streak, and consecutive are identical, just continue
              ## Unless you're in last range of ranges
              if(j == length(candidate_ranges))
                cat(paste(" - End range:", current_item[2], '\n'))
            }
          } ## end for streaks
        } ## More than one range

        ## Last value a Greather than?
        if(length(candidates_between_res_set[[length(candidates_between_res_set)]]) == 1)
          cat(candidates_between_res_set[[length(candidates_between_res_set)]], '\n')
      }

      if(!is.na(rosetta_stone_obj$factor_vals[[i]])) {
        tbits_tcol_0 <- paste(tbits_tcol, collapse="")
        t_levels <- rosetta_stone_obj$factor_vals[[i]][[1]]
        matching_positions <- which(sapply(rosetta_stone_obj$vals[[i]], these_2_match, tbits_tcol_0))
        cat(paste(rosetta_stone_obj$var_names[i], "is any of {", paste(unique(t_levels[matching_positions]), collapse = ", "), '} '))
      }
    }
  }
  cat('\n')
}

