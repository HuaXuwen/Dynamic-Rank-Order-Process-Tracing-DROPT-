

### Combine datasets with DROPT measures (maybe this step is unecessary for you Arian!) ###

Correlation.examine_Color<-drag_and_drop_count_Color_long%>%
  left_join(touch_order_analysis.long_Color%>%select(ResponseId,order,item.f),by=c("ResponseId","item.f"))%>%
  left_join(Distance_Color.cleanup.df%>%select(ResponseId,distance,item.f),by=c("ResponseId","item.f"))%>%
  mutate(Drag_Count.Ind=N_ind,
         order=-order, 
         distance.r=-distance) # I reverse coded both order and distance so we see positive correlations..


### Function to calculate correlations for each participant and then plot (written with the help of chatGPT, of course..) ### 

get_respondent_correlations <- function(df) {
  if (nrow(df) < 3) return(NULL)  # skip if not enough data for correlation; which we would never expect to happen in our dataset..
  
  oc_test <- cor.test(df$order, df$Drag_Count.Ind)
  od_test <- cor.test(df$order, df$distance.r)
  cd_test <- cor.test(df$Drag_Count.Ind, df$distance.r)
  
  tibble(
    ResponseId = unique(df$ResponseId),
    measure = c("OC", "OD", "CD"),
    correlation = c(oc_test$estimate, od_test$estimate, cd_test$estimate),
    p_value = c(oc_test$p.value, od_test$p.value, cd_test$p.value)
  )
}

# Apply to each respondent
respondent_results <- Correlation.examine_Color %>%
  group_by(ResponseId) %>%
  group_split() %>%
  map_dfr(get_respondent_correlations)

respondent_results <- respondent_results %>%
  mutate(
    Correlation = case_when(
      measure == "OC" ~ "Drag Order & Count",
      measure == "OD" ~ "Drag Order & Distance",
      measure == "CD" ~ "Drag Count & Distance"
    ),
    signif = if_else(p_value < 0.05, "Significant", "Not Significant")
  )

summary_labels <- respondent_results %>%
  group_by(Correlation) %>%
  summarise(
    mean_corr = mean(correlation, na.rm = TRUE),
    median_corr = median(correlation, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(respondent_results, aes(x = Correlation, y = correlation)) +
  geom_violin(fill = "gray85", color = "gray40", width = 0.9) +
  
  geom_jitter(aes(color = signif), width = 0.15, height = 0, size = 2.5, alpha = 0.8) +
  
  # Add text labels for mean and median only
  geom_text(
    data = summary_labels,
    aes(x = Correlation, y = 1.1, label = sprintf("Mean = %.2f", mean_corr)),
    vjust = -1.2, color = "blue", size = 4.5
  ) +
  geom_text(
    data = summary_labels,
    aes(x = Correlation, y = 1.2, label = sprintf("Median = %.2f", median_corr)),
    vjust = 2.2, color = "red", size = 4.5
  ) +
  
  scale_color_manual(values = c("Significant" = "steelblue", "Not Significant" = "grey")) +
  theme_minimal(base_size = 14) +
  labs(
    title = "Per-Respondent Correlations Between Drag Measures",
    x = "Variable Pair",
    y = "Correlation Coefficient",
    color = "Significance (< .05)"
  )


