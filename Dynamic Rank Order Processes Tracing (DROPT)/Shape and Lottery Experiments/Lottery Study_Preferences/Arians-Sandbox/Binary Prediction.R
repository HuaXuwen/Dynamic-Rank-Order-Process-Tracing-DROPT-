### First, create a new version of the binary data frame
# In this df, we need every participants to have 10 rows: 2 per bet

# Duplicate the data frame
binary.rm_v2 <- binary.rm

# Keep only the specified columns
binary.rm_v2 <- binary.rm_v2[, c("ResponseId", "riskPref", "binary_choice", "bet_number", "Chose_P_Bet", "amt_first_touch")]

# Duplicate each row
binary.rm_v2 <- binary.rm_v2[rep(1:nrow(binary.rm_v2), each = 2), ]

# Add the new columns with NA to fill initially
binary.rm_v2$prob <- NA
binary.rm_v2$amt <- NA
binary.rm_v2$bet_type <- NA
binary.rm_v2$choice <- NA 

# Sort by ResponseId
binary.rm_v2 <- binary.rm_v2[order(binary.rm_v2$ResponseId), ]

# Define the sequence of values for prob, amt, and bet_type
prob_seq <- c(49, 23, 77, 24, 95, 83, 63, 55, 61, 19)
amt_seq <- c(5.72, 12.17, 3.64, 11.67, 2.95, 3.38, 4.44, 5.09, 4.59, 14.74)
bet_type_seq <- c("P-Bet", "S-Bet", "P-Bet", "S-Bet", "P-Bet", "S-Bet", "P-Bet", "S-Bet", "P-Bet", "S-Bet")

# Apply values by ResponseId in the order Bet1, Bet1, Bet2, Bet2, ... Bet5, Bet5
binary.rm_v2 <- do.call(rbind, lapply(split(binary.rm_v2, binary.rm_v2$ResponseId), function(df) {
  # Ensure bet_number order is Bet1, Bet1, Bet2, Bet2, ...
  df <- df[order(df$bet_number), ]
  
  # Assign the sequences
  df$prob <- prob_seq
  df$prob.c <- scale(prob_seq)
  df$amt <- amt_seq
  df$amt.c <- scale(amt_seq)
  df$bet_type <- bet_type_seq
  
  # Populate choice column
  df$choice <- ifelse(
    (df$Chose_P_Bet == 1 & df$bet_type == "P-Bet") |
      (df$Chose_P_Bet == 0 & df$bet_type == "S-Bet"),
    1, 0
  )
  
  df
}))

# Remove row names so they become default numeric indices
rownames(binary.rm_v2) <- NULL

# Run model - best performing 
set1.distance_M3 <- clmm(
  as.factor(set1_rank.r) ~ set1_prob.c + set1_amt.c + set1_drag_distance.r + (1|bet_label)+
    (set1_prob.c + set1_amt.c + set1_drag_distance.r | ResponseId),
  data = master_df
)


# Predict base and extended models with the function shown above
predict_binary_with_amtft_sensitivity <- function(model, data) {
  re_df <- ranef(model)$ResponseId |> as.data.frame(check.names = FALSE)
  re_df$ResponseId <- rownames(ranef(model)$ResponseId)
  re_df <- re_df |>
    dplyr::rename(b_prob = `set1_prob.c`, b_amt = `set1_amt.c`)
  for (nm in c("b_prob","b_amt")) if (!nm %in% names(re_df)) re_df[[nm]] <- 0
  fe <- model$beta
  fe_prob <- if ("set1_prob.c" %in% names(fe)) unname(fe["set1_prob.c"]) else 0
  fe_amt  <- if ("set1_amt.c"  %in% names(fe)) unname(fe["set1_amt.c"])  else 0
  
  df <- data |>
    left_join(re_df, by = "ResponseId") |>
    mutate(
      latent_base = (fe_prob + b_prob) * prob.c +
        (fe_amt  + b_amt)  * amt.c,
      latent_ext  = (fe_prob + b_prob + amt_first_touch) * prob.c +
        (fe_amt  + b_amt  + amt_first_touch) * amt.c
    )
  
  trial_summ <- df |>
    group_by(ResponseId, bet_number) |>
    summarise(
      pred_type_base = bet_type[which.max(latent_base)],
      pred_type_ext  = bet_type[which.max(latent_ext)],
      actual_type    = ifelse(first(Chose_P_Bet) == 1, "P-Bet", "S-Bet"),
      .groups = "drop"
    )
  
  tibble(
    acc_base = mean(trial_summ$pred_type_base == trial_summ$actual_type),
    acc_ext  = mean(trial_summ$pred_type_ext  == trial_summ$actual_type)
  )
}

predict_binary_with_amtft_sensitivity(set1.distance_M3, binary.rm_v2)


## Model Comparison ##
compare_binary_models_sensitivity <- function(model, data) {
  # ---- 1) Random effects for ResponseId (robust to missing REs)
  re_list <- ranef(model)
  if (is.list(re_list) && !is.null(re_list$ResponseId)) {
    re_mat <- re_list$ResponseId
    re_df  <- data.frame(re_mat, check.names = FALSE)
    re_df$ResponseId <- rownames(re_mat)
  } else {
    re_df <- data.frame(ResponseId = unique(data$ResponseId), check.names = FALSE)
  }
  
  # rename RE slopes if present, fill missing with 0
  if ("set1_prob.c" %in% names(re_df)) re_df <- dplyr::rename(re_df, b_prob = `set1_prob.c`)
  if ("set1_amt.c"  %in% names(re_df)) re_df <- dplyr::rename(re_df, b_amt  = `set1_amt.c`)
  for (nm in c("b_prob","b_amt")) if (!nm %in% names(re_df)) re_df[[nm]] <- 0
  
  # ---- 2) Fixed effects (no intercept; clmm uses thresholds)
  fe <- model$beta
  fe_prob <- if ("set1_prob.c" %in% names(fe)) unname(fe["set1_prob.c"]) else 0
  fe_amt  <- if ("set1_amt.c"  %in% names(fe)) unname(fe["set1_amt.c"])  else 0
  
  # ---- 3) Join and build latent scores
  # NOTE: expects columns: ResponseId, bet_number, bet_type ("P-Bet"/"S-Bet"),
  #                        prob.c, amt.c, amt_first_touch, Chose_P_Bet (0/1)
  df <- data %>%
    left_join(re_df, by = "ResponseId") %>%
    mutate(
      latent_base = (fe_prob + b_prob) * prob.c +
        (fe_amt  + b_amt)  * amt.c,
      # sensitivity version: add amt_first_touch to BOTH slopes
      latent_ext  = (fe_prob + b_prob + amt_first_touch) * prob.c +
        (fe_amt  + b_amt  + amt_first_touch) * amt.c
    )
  
  # ---- 4) Trial-level predictions and actuals
  trial_preds <- df %>%
    group_by(ResponseId, bet_number) %>%
    summarise(
      pred_base = bet_type[which.max(latent_base)],
      pred_ext  = bet_type[which.max(latent_ext)],
      actual    = ifelse(first(Chose_P_Bet) == 1, "P-Bet", "S-Bet"),
      .groups = "drop"
    )
  
  # ---- 5) Per-participant accuracy
  per_id <- trial_preds %>%
    group_by(ResponseId) %>%
    summarise(
      acc_base = mean(pred_base == actual),
      acc_ext  = mean(pred_ext  == actual),
      delta    = acc_ext - acc_base,
      .groups = "drop"
    )
  
  # ---- 6) Tie summary print (like your original function’s message)
  tie_counts <- per_id %>%
    summarise(
      n_ids   = dplyr::n(),
      n_ties  = sum(acc_base == acc_ext),
      n_better= sum(acc_ext >  acc_base),
      n_worse = sum(acc_ext <  acc_base),
      .groups = "drop"
    )
  
  cat(sprintf(
    "Per-participant accuracy: %d IDs total | improved: %d | tied: %d | worse: %d\n",
    tie_counts$n_ids, tie_counts$n_better, tie_counts$n_ties, tie_counts$n_worse
  ))
  
  # ---- 7) Overall accuracy + McNemar on paired correctness (all trials pooled)
  tbl <- table(trial_preds$pred_base == trial_preds$actual,
               trial_preds$pred_ext  == trial_preds$actual)
  mc <- mcnemar.test(tbl)
  
  overall <- tibble(
    overall_base = mean(trial_preds$pred_base == trial_preds$actual),
    overall_ext  = mean(trial_preds$pred_ext  == trial_preds$actual)
  )
  
  list(
    per_participant = per_id,
    overall         = overall,
    mcnemar_table   = tbl,
    mcnemar_test    = mc
  )
}


res <- compare_binary_models_sensitivity(set1.distance_M3, binary.rm_v2)
res$overall
res$per_participant
res$mcnemar_test