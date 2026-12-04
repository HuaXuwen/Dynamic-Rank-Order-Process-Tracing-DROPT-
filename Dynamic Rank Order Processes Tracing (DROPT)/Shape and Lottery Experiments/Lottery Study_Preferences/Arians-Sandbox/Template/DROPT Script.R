### Introduction ###

# This is a script to obtain the DROPT measures from the two embedded data (ED)
# fields in Qualtrics: RankProcess and RankProcess_all. If there are multiple 
# ranking tasks in the survey, we would have to create separate ED fields for
# each of the ranking tasks. For simplicity, we focus on a single ranking
# task in this survey. A .qsf file, which contains the JavaScript necessary
# to collect the DROPT data, is available on the following OSF: <TBD>  

# Notes:
# 1) There are some degrees of freedom in the analysis of DROPT. For instance,
# how do we determine the order when which item was ranked? What about the drag distance?
# We have opted to focus on the FIRST drag-and-drops and ignore the others (i.e.,
# if an items is dragged multiple times, we only count the first drag-and-drop to
# determine the order and drag distance)
# 2) The mock data used in this analysis is a very simple data frame,
# obtained by previewing the .qsf (survey including the Java Script) several
# times. The data only contains a few observations, which is supposed to 
# exemplify the process

### SETUP ###

library(tidyverse)

# Reading in a mock data frame 
data <- read.csv("mock_data.csv") %>%
  dplyr::slice(3:n()) #remove the first 2 rows (no useful information)


### STEP 1: DATA FORMATTING & EXCLUSIONS ###


# The goal of this step is to create a clean data frame from the recorded data. 
# Using the “RankProcess” and “RankProcess_all” columns, we first restructure 
# the ranking logs into a long-format data frame called “RankProcess.df”. 
# This data frame (a) records each intermediate ranking state, (b) identifies 
# which item was moved at each step, and (c) retains basic timing information. 
# We also add a column “item.f”, which provides a textual label for the moved 
# item. To ensure data quality, we exclude respondents with order strings in 
# an unexpected format, missing or unmatched entries between “RankProcess” 
# and “RankProcess_all”, or otherwise invalid logs.


RankProcess.df <- data %>%
  dplyr::select(ResponseId, RankProcess) %>%
  separate_rows(RankProcess, sep = "}") %>% # separate data into long format 
  mutate(RankProcess = gsub("[{}]", "", RankProcess)) %>% # remove curly brackets
  filter(RankProcess!="") %>% # an empty obs is generated for each subject -> remove
  separate(RankProcess, into = c("timing", "order"), sep = ";") %>%
  group_by(ResponseId) %>%
  mutate(step=row_number()-1) %>% # first row records the initial position of items
  dplyr::select(step,everything()) %>%
  ungroup()

# Remove invalid observations
RankProcess.df$order <- trimws(RankProcess.df$order)
is_valid <- grepl("^\\d+(,\\d+){4}$", RankProcess.df$order) # we have 5 items; 
# the code checks for 4 numbers after the comma; adjust if different number
bug_respondents <- RankProcess.df %>%
  filter(!is_valid) %>%
  pull(ResponseId)
RankProcess.df<-RankProcess.df%>%
  filter(!ResponseId %in% c(bug_respondents)) # remove data from bug respondents

# Now, prepare RankProcess_all. We need this column to determine which item was
# moved (we can achieve the same intermediary order recorded in RankProcess by
# moving different items. RankProcess_all tells us which item was moved).
# The steps involved are basically the same

RankProcess_all.df <- data %>%
  dplyr::select(ResponseId, RankProcess_all) %>%
  separate_rows(RankProcess_all, sep = "}") %>%
  mutate(RankProcess_all = gsub("[{}]", "", RankProcess_all)) %>%
  filter(RankProcess_all!="") %>%
  separate(RankProcess_all, into = c("timing", "order_all"), sep = ";")

RankProcess.df<-RankProcess.df %>%
  left_join(RankProcess_all.df,by=c("ResponseId","timing")) %>%
  mutate(item_moved= sub(",.*", "", order_all)) %>% # # Retain only the value 
  #before the first comma. This is because the we are asking JavaScript to 
  #capture the order at the moment of mousedown, with RankProcess_all.df, prior to
  #Qualtrics fully integrating the order. Additionally, the moved item consistently 
  #appears first in the recorded sequence (tested with the "inspect" function), 
  #a feature we use to identify the item taken. This behavior should be 
  #periodically checked to confirm if Qualtrics updates any underlying processes.
  ungroup() %>%
  mutate(item_moved = as.numeric(item_moved),
         item.f = as.factor(case_when(
           item_moved==1 ~ "Item_1",
           item_moved==2 ~ "Item_2",
           item_moved==3 ~ "Item_3",
           item_moved==4 ~ "Item_4",
           item_moved==5 ~ "Item_5" # Use the "inspect" element in Qualtrics
           # to determine the number of the items
         )))

# Address Incorrect Data Recording

na_subj<-RankProcess.df%>%
  filter(is.na(item_moved))%>%
  pull(ResponseId)  # some respondents have missing item moved - 
# meaning that there are items in the rank process that cannot be matched 
# with  Rank process all. This only occurs in rare cases and 
# we remove data from these respondents.

RankProcess.df$order_all <- trimws(RankProcess.df$order_all)
Invalid <- grepl("^\\d+(,\\d+){4}$", RankProcess.df$order_all)
bug_respondents <- RankProcess.df %>%
  filter(Invalid & timing!=0) %>%
  pull(ResponseId)
RankProcess.df<-RankProcess.df%>%
  filter(!ResponseId %in% c(na_subj,bug_respondents))

# add information on timing
RankProcess.df <- RankProcess.df %>%
  mutate(timing = trimws(timing)) %>%
  separate(timing, into = c("drag_start", "drag_end"), sep = ",", fill = "right", remove = FALSE) %>%
  mutate(across(c(drag_start, drag_end), ~ {
    x <- trimws(.)
    x <- as.numeric(x)
    ifelse(x == 0, NA, x)
  }))


### STEP 2: DRAG COUNT ###

# The goal of this step is to create a separate data frame, which records 
# per-item level drag counts. From “RankProcess.df”, we compute per-item drag 
# counts by excluding the initial state (step = 0, which corresponds to the 
# initial order) and counting how often each item appears as “item_moved”. 
# This yields a respondent-level wide table (“drag_count_wide.df”) with one 
# column per item (here, “Item_1” through “Item_5”). For modeling, we reshape 
# to long format (“Count.df”) with “item.f” and “drag_count”.


# wide format
drag_count_wide.df <- RankProcess.df %>%
  filter(step!=0)%>% # step=0 shows initial rank and is not meaningful to count drags
  group_by(ResponseId)%>%
  dplyr::summarize(Item_1 = sum(item_moved==1),
                   Item_2 = sum(item_moved==2),
                   Item_3 = sum(item_moved==3),
                   Item_4 = sum(item_moved==4),
                   Item_5 = sum(item_moved==5))%>%
  ungroup() 

# long format (for regressions)
Count.df <- drag_count_wide.df %>%
  pivot_longer(
    cols = starts_with("item_"),
    names_to = "item.f",
    values_to = "drag_count"
  )


### STEP 3: DRAG ORDER ###

# This step is conceptually similar to step 2 and aims to create a 
# long-format data frame with one column for the drag order. Please note 
# that this step involves an important choice: How to code the order of 
# items that we either not touched or touched twice. In our studies and 
# this template, we opted to code untouched items as the maximum observed 
# order plus one, and only consider the first time an item is touched 
# (i.e., if an item is touched multiple times, only the first touch 
# will count as order).
# From “RankProcess.df”, exclude the initial state (step = 0) 
# and, within each respondent, sort rows by step. By default, we 
# keep only the first time each item is moved (“!duplicated(item_moved”)), 
# then assign an ordinal order (1, 2, …) reflecting the sequence in which
# items were moved. Next, create a complete respondent × item grid 
# (Order.df) so every item has an order. Join the observed orders and 
# compute each respondent’s “max_order”; items never moved are coded as 
# “max_order + 1” (i.e., “last + 1”). Alternatives for untouched items 
# include using the maximum possible order, the observed max_order, or NA, 
# depending on the research question and design.

touch_order_wide.df <- RankProcess.df %>%
  filter(step != 0) %>% # step 0 has no meaning
  group_by(ResponseId) %>%
  arrange(step) %>%
  filter(!duplicated(item_moved)) %>% # this is matter of analysis choice. 
  # If we only want to take into account the first time an item is moved,
  # this is the right way. However, if a single item can receive several
  # orders (e.g., touched first, third, seventh), we have to leave out this step
  mutate(order = row_number()) %>%
  ungroup()


Order.df <- expand_grid(
  ResponseId = unique(touch_order_wide.df$ResponseId),
  item.f = unique(touch_order_wide.df$item.f)
)


order_max.df<- Order.df %>%
  left_join(
    dplyr::select(touch_order_wide.df, ResponseId, item.f, order),
    by = c("ResponseId","item.f")
  ) %>%
  left_join(
    touch_order_wide.df %>%
      dplyr::select(ResponseId) %>%
      filter(!duplicated(ResponseId)),
    by = c("ResponseId")
  ) %>%
  group_by(ResponseId) %>%
  dplyr::summarize(max_order = max(order, na.rm = TRUE))

Order.df <- Order.df %>%
  left_join(
    dplyr::select(touch_order_wide.df, ResponseId, item.f, order), 
    by = c("ResponseId", "item.f")
  ) %>%
  left_join(
    touch_order_wide.df %>% 
      dplyr::distinct(ResponseId),
    by = "ResponseId"
  ) %>%
  left_join(order_max.df, by = "ResponseId") %>%
  mutate(order = case_when(
    !is.na(order) ~ order,
    TRUE ~ max_order + 1
  )) # this (i.e., max order = 1) is an option to code the order for items that 
# were NOT touched. An alternative is to give them the max order (here: 5), 
# or to put "NA" (loses a lot of data often though)


### STEP 4: DRAG DISTANCE ###

# Step 4 is conceptually analogous to steps 2 and 3 and aims to create a 
# long-format data frame in which the drag distance between two consecutive 
# ranking steps is stored on an item level. This step involves two additional 
# analysis decisions: How to code the distance of multiple drag-and-drops per 
# item, and how to code no drag-and-drop. Similar to step 3, we decided to only 
# consider the first drag-and-drop made, and code the drag distance of items 
# that were not touched as zero. 
# From “RankProcess.df”, we first split the recorded “order” string into item 
# positions (Rank1 to Rank5). For each respondent and step, we determine the 
# current and previous position of every item, which allows us to compute 
# whether the moved item went up (negative values since the rank decreased) 
# or down (positive values since the rank increased) the list, as well as 
# the size of the movement. We also extract the drag time in ms (“drag_time_ms”).
# Next, we remove the initial state (step = 0) and keep only the first observed 
# movement per item. We then expand to a complete respondent × item grid, 
# so each item has a distance value. Finally, we create two unified 
# distance measures:
#   
# •	“distance”: negative = up, positive = down,
# •	“distance.r”: reversed-coded distance; more intuitive and useful for analyses.
# 
# The resulting dataset contains, for each respondent and item, both drag 
# distance measures and the time taken to complete the move.


Distance.df <-RankProcess.df %>%
  group_by(ResponseId)%>%
  mutate(
    parts = str_split(order, ",") # Split the collected string into parts based on commas
  ) %>%
  mutate(
    Rank1 = sapply(parts, function(x) x[1]),  # Extract before 1st comma
    Rank2 = sapply(parts, function(x) x[2]),  # Extract before 2nd comma
    Rank3 = sapply(parts, function(x) x[3]),  # Extract before 3rd comma
    Rank4 = sapply(parts, function(x) x[4]),  # Extract before 4th comma
    Rank5 = sapply(parts, function(x) ifelse(length(x) > 4, x[5], NA))  # Extract after 5th comma
  ) %>%
  dplyr::select(-parts)

items <- c("1", "2", "3", "4", "5") # important: double-check these numbers using the 
# 'inspect' elements in your browser. Sometimes, Qualtrics assigns other numbers to
# these items. You can also have a glimpse at the first few entries of "RankProcess.df"
# in the original data; this will give you an item of the way the items are numbered

for (item in items) {
  Distance.df[[paste0("current_", item)]] <- NA_integer_
}

Distance.df <- Distance.df %>%
  rowwise() %>%
  mutate(
    across(
      starts_with("current_"),
      ~ {
        item_number <- str_remove(cur_column(), "current_")  # Extract the item number
        case_when(
          Rank1 == item_number ~ 1,
          Rank2 == item_number ~ 2,
          Rank3 == item_number ~ 3,
          Rank4 == item_number ~ 4,
          Rank5 == item_number ~ 5,
          TRUE ~ 1
        )
      }
    )
  ) %>%
  ungroup()


for (item in items) {
  Distance.df[[paste0("last_", item)]] <- lag(Distance.df[[paste0("current_", item)]])
}


Distance.df <- Distance.df %>%
  group_by(ResponseId) %>%
  rowwise() %>%
  mutate(
    current_item_moved = get(paste0("current_", item_moved)),  # Get the rank of the moved item from current columns
    last_item_moved = get(paste0("last_", item_moved)),        # Get the rank of the moved item from last columns
    # Determine the movement direction; we should not see any "no_change"
    move_direction = case_when(
      is.na(last_item_moved) ~ "no_change",  
      current_item_moved < last_item_moved ~ "up",
      current_item_moved > last_item_moved ~ "down",
      TRUE ~ "no_change"
    )
  ) %>%
  ungroup()


Distance.df <- Distance.df %>%
  group_by(ResponseId) %>%
  filter(step!=0) # need to retain step 0 for steps that come before, but now we
# can remove that step since it doesn't have any meaning

# calculate the drag distance
Distance.df  <- Distance.df %>%
  mutate(distance_1 = current_1 - last_1,
         distance_2 = current_2 - last_2,
         distance_3 = current_3 - last_3,
         distance_4 = current_4 - last_4,
         distance_5 = current_5 - last_5,
         drag_time_ms = drag_end - drag_start) %>% #drag time is in milliseconds, hence "ms"
  dplyr::select(drag_time_ms, distance_1 ,distance_2, distance_3, distance_4, distance_5,
         order, item.f, step, ResponseId)
# important: negative drag distances mean dragged UP; positive means DOWN

# Keep only the first row per ResponseId × item.f (based on 'step')
Distance_clean.df <- Distance.df %>%
  group_by(ResponseId) %>%
  arrange(step) %>%
  filter(!duplicated(item.f)) %>%
  ungroup()

# Create full grid (5 items per ResponseId)
unique_ResponseIds <- Distance_clean.df %>%
  distinct(ResponseId) %>%
  pull(ResponseId)

Distance_exp.df <- expand.grid(
  ResponseId = unique_ResponseIds,
  item.f = paste0("Item_", 1:5),
  stringsAsFactors = FALSE
)

# Join with distance columns
Distance_joined.df <- Distance_exp.df %>%
  left_join(
    Distance_clean.df %>% 
      dplyr::select(ResponseId, item.f, 
                    distance_1, distance_2, distance_3, distance_4, distance_5,
                    drag_time_ms),
    by = c("ResponseId", "item.f")
  )

# Create unified `distance` and `distance.r` columns
Distance.df <- Distance_joined.df %>%
  mutate(
    distance = case_when(
      item.f == "Item_1" ~ distance_1,
      item.f == "Item_2" ~ distance_2,
      item.f == "Item_3" ~ distance_3,
      item.f == "Item_4" ~ distance_4,
      item.f == "Item_5" ~ distance_5,
      TRUE ~ NA_real_
    ),
    distance = ifelse(is.na(distance), 0, distance),
    distance.r = -1 * distance
  )


### STEP 5: MERGING DATAFRAMES ###

# In the final step, we merge the outputs from Steps 2 to 4 into a single, 
# long-format dataset (“DROPT.df”). This table combines, for each 
# respondent × item, the per-item drag count (“drag_count”), drag order 
# (“order”), drag distance (“distance”, “distance.r”), and drag time 
# (“drag_time_ms”). This is the final output, which can be used 
# for further analysis.

DROPT.df <- Count.df %>%
  dplyr::select(ResponseId, item.f, drag_count) %>%
  left_join(
    Order.df %>% dplyr::select(ResponseId, item.f, order),
    by = c("ResponseId", "item.f")
  ) %>%
  left_join(
    Distance.df %>% dplyr::select(ResponseId, item.f, drag_time_ms, distance, distance.r),
    by = c("ResponseId", "item.f")
  )


# Optional, final step: Delete unnecessary and helper data frames
rm(Distance_clean.df, Distance_exp.df, Distance_joined.df, drag_count_wide.df, order_max.df,
   RankProcess.df, RankProcess_all.df, touch_order_wide.df) 