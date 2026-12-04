get_DROPT_order <- function(
    data,
    dat_long,
    initial_data,
    item_labels,
    item_codes,
    condition_label = "condition",
    step_col = "step",
    response_id_col = "ResponseId",
    item_col = "item.f",
    item_moved_col = "item_moved",
    prefix_initial = "initial.items_",
    condition_value = "condition_name"  # example: "pref1"
) {
  # Step 1: Filter and order
  touch_order <- data %>%
    filter(.data[[step_col]] != 0) %>%
    group_by(.data[[response_id_col]]) %>%
    arrange(.data[[step_col]]) %>%
    filter(!duplicated(.data[[item_moved_col]])) %>%
    mutate(order = row_number()) %>%
    ungroup() %>%
    mutate(!!condition_label := condition_value)

  # Step 2: Expand to all items × respondent
  long_df <- expand_grid(
    !!response_id_col := unique(touch_order[[response_id_col]]),
    !!item_col := unique(touch_order[[item_col]])
  )

  # Step 3: Add in order and condition
  order_max <- long_df %>%
    left_join(touch_order %>% select(all_of(c(response_id_col, item_col, "order"))),
              by = c(response_id_col, item_col)) %>%
    left_join(touch_order %>%
                select(all_of(c(response_id_col, condition_label))) %>%
                filter(!duplicated(.data[[response_id_col]])),
              by = response_id_col) %>%
    group_by(.data[[response_id_col]]) %>%
    dplyr::summarize(max_order = max(order, na.rm = TRUE), .groups = "drop")

  long_df <- long_df %>%
    left_join(touch_order %>% select(all_of(c(response_id_col, item_col, "order"))),
              by = c(response_id_col, item_col)) %>%
    left_join(touch_order %>%
                select(all_of(c(response_id_col, condition_label))) %>%
                filter(!duplicated(.data[[response_id_col]])),
              by = response_id_col) %>%
    left_join(order_max, by = response_id_col) %>%
    mutate(order = if_else(!is.na(order), order, max_order + 1))

  # Step 4: Add rank.Amount and rank.Prob
  long_df <- long_df %>%
    mutate(
      rank.Amount = case_when(
        !!sym(item_col) == item_labels[1] ~ 1,
        !!sym(item_col) == item_labels[2] ~ 2,
        !!sym(item_col) == item_labels[3] ~ 3,
        !!sym(item_col) == item_labels[4] ~ 4,
        !!sym(item_col) == item_labels[5] ~ 5,
        !!sym(item_col) == item_labels[6] ~ 6
      ),
      rank.Prob = case_when(
        !!sym(item_col) == item_labels[1] ~ 6,
        !!sym(item_col) == item_labels[2] ~ 5,
        !!sym(item_col) == item_labels[3] ~ 4,
        !!sym(item_col) == item_labels[4] ~ 3,
        !!sym(item_col) == item_labels[5] ~ 2,
        !!sym(item_col) == item_labels[6] ~ 1
      )
    )

  # Step 5: Add initial rank
  long_df <- long_df %>%
    left_join(initial_data %>%
                select(all_of(c(response_id_col, paste0(prefix_initial, item_codes)))),
              by = response_id_col) %>%
    mutate(
      initial.rank = case_when(
        !!sym(item_col) == item_labels[1] ~ .data[[paste0(prefix_initial, item_codes[1])]],
        !!sym(item_col) == item_labels[2] ~ .data[[paste0(prefix_initial, item_codes[2])]],
        !!sym(item_col) == item_labels[3] ~ .data[[paste0(prefix_initial, item_codes[3])]],
        !!sym(item_col) == item_labels[4] ~ .data[[paste0(prefix_initial, item_codes[4])]],
        !!sym(item_col) == item_labels[5] ~ .data[[paste0(prefix_initial, item_codes[5])]],
        !!sym(item_col) == item_labels[6] ~ .data[[paste0(prefix_initial, item_codes[6])]]
      ),
      initial.rank.r = 7 - initial.rank,
      initial.rank.r = relevel(factor(initial.rank.r), ref = 6)
    ) %>%
    select(-starts_with(prefix_initial))

  # Step 6: Merge with dat_long
  long_df <- long_df %>%
    left_join(dat_long %>%
                select(all_of(c(response_id_col, item_col, "Prob", "Amt"))),
              by = c(response_id_col, item_col))

  return(long_df)
}


# touch_order_analysis.long_pref1
touch_order_analysis.long_Amount <- get_DROPT_order(
  data = RankProcess_Amount,
  dat_long = dat_long1,
  initial_data = initial.dat_amount,
  item_labels = c("Pr6_Amt1", "Pr5_Amt2", "Pr4_Amt3", "Pr3_Amt4", "Pr2_Amt5", "Pr1_Amt6"),
  item_codes = c("49", "50", "64", "65", "67", "68"),
  condition_value = "Amount"
)



touch_order_analysis_pref1<-RankProcess_Prefer1%>%
  filter(step!=0)%>%
  group_by(ResponseId)%>%
  arrange(step)%>%
  filter(!duplicated(item_moved))%>%
  mutate(order=row_number())%>%
  ungroup()%>%
  mutate(condition="pref1")



touch_order_analysis.long_Prefer1 <- expand_grid(
  ResponseId = unique(touch_order_analysis_pref1$ResponseId),
  item.f = unique(touch_order_analysis_pref1$item.f)
)


order_max.SUBJ_pref1<-touch_order_analysis.long_Prefer1%>%
  left_join(touch_order_analysis_pref1%>%select(ResponseId,item.f,order),by=c("ResponseId","item.f"))%>%
  left_join(touch_order_analysis_pref1%>%select(ResponseId,condition)%>%filter(!duplicated(ResponseId)),by=c("ResponseId"))%>%
  group_by(ResponseId)%>%
  dplyr::summarize(max_order=max(order,na.rm = T))

touch_order_analysis.long_pref1<-touch_order_analysis.long_Prefer1%>%
  left_join(touch_order_analysis_pref1%>%select(ResponseId,item.f,order),by=c("ResponseId","item.f"))%>%
  left_join(touch_order_analysis_pref1%>%select(ResponseId,condition)%>%filter(!duplicated(ResponseId)),by=c("ResponseId"))%>%left_join(order_max.SUBJ_pref1,by="ResponseId")%>%
  mutate(order = case_when(!is.na(order)~order,
                           TRUE~max_order+1))


touch_order_analysis.long_pref1<-touch_order_analysis.long_pref1%>%
  mutate(rank.Amount=case_when(
    item.f=="Pr6_Amt1" ~1,
    item.f=="Pr5_Amt2" ~ 2,
    item.f== "Pr4_Amt3" ~ 3,
    item.f== "Pr3_Amt4" ~ 4,
    item.f == "Pr2_Amt5" ~ 5,
    item.f == "Pr1_Amt6" ~6
  ),
  rank.Prob=case_when(
    item.f=="Pr6_Amt1" ~6,
    item.f=="Pr5_Amt2" ~ 5,
    item.f== "Pr4_Amt3" ~ 4,
    item.f== "Pr3_Amt4" ~ 3,
    item.f == "Pr2_Amt5" ~ 2,
    item.f == "Pr1_Amt6" ~1))%>%
  left_join(initial.dat_pref1%>%select(ResponseId,starts_with("initial.items_")),by="ResponseId")%>%
  mutate(initial.rank=case_when(
    item.f=="Pr6_Amt1" ~ initial.items_49,
    item.f=="Pr5_Amt2" ~ initial.items_50,
    item.f=="Pr4_Amt3" ~ initial.items_64,
    item.f=="Pr3_Amt4" ~ initial.items_65,
    item.f=="Pr2_Amt5" ~ initial.items_67,
    item.f=="Pr1_Amt6" ~ initial.items_68
  ),
  initial.rank.r=7-initial.rank,
  initial.rank.r = relevel(factor(initial.rank.r), ref = 6)
  )%>%
  select(-c(starts_with("initial.items_")))%>%
  left_join(dat_long%>%select(ResponseId,item.f,Prob,Amt),by=c("ResponseId","item.f"))