# Required packages
library(gt)
library(webshot2)

# cost df should have 3 columns:
# 1. global_cost = total cost in study area
# 2. cost = cost in selected parcels
# 3. percent_total_cost = cost/global_cost * 100

cost_summarytable <- function(df, subtitle) {
  df |>
    gt()|>
    tab_header(title="Fishing Effort in Selected Parcels", 
               subtitle = subtitle)|>
    cols_label(
      global_cost ="Total fishing effort in study area",
      cost = "Effort in selected parcels",
      percent_total_cost = "Percentage of total fishing selected"
    )|>
    fmt_number(columns=c(global_cost, cost), decimals=1)|>
    fmt_number(columns=c(percent_total_cost), decimals=2)|>
    tab_style(
      style = cell_borders(sides = "right", color = "grey70", weight = px(1)),
      locations = list(
        cells_body(columns = everything()),
        cells_column_labels(columns = everything())
      )
    )|>
    tab_options(table.font.size=10)
}

# features df should have 5 columns
# 1. feature
# 2. total_amount = total number of that feature in area
# 3. absolute_target
# 4. absolute_held
# 5. relative_held 

# these are all part of the eval_target_coverage output but you should select
# them out of the larger output

features_summarytable <- function(df, subtitle){
  
  df|>
    gt(rowname_col = "feature")|>
    tab_header(title="Features Conserved in Selected Parcels",
               subtitle=subtitle)|>
    cols_label(feature="Feature",
               total_amount = "Feature abundance across study area",
               absolute_target = "Amount targeted for conservation",
               absolute_held ="Amount conserved",
               relative_held = "Percent conserved")|>
    tab_row_group(label="Hydrothermal Vents", rows=feature %in% "vents")|>
    tab_row_group(label="Seamounts", rows=feature %in% c("shallow", "middle", "deep"))|>
    tab_row_group(label="Taxa (in 1000s of occurrences)", rows= feature %in% taxa)|>
    fmt_number(columns=everything(), decimals=2)|>
    tab_style(
      style = cell_borders(sides = "right", color = "grey70", weight = px(1)),
      locations = list(
        cells_body(columns = everything()),
        cells_column_labels(columns = everything())
      )
    )|>
    tab_options(table.font.size=10)
}

# Apply function to your feature data function
# table_name_UPDATE <- features_summarytable(dataframe_name_UPDATE)

# Save as png
 # gtsave(data = table_name_UPDATE, 
     #  filename = "file_name_UPDATE.png",
     #  path = here("outputs/tables"))