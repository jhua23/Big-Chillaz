library(dplyr)

label_treatments <- function(df, trt_col = Temp_Trt) {
  
  trt_levels <- c(
    # Experiment 1
    "E1_A", "E1_B", "E1_C", "E1_D", "E1_E", "E1_F",
    # Experiment 2
    "E2_B5", "E2_B8", "E2_B12", "E2_B18", "E2_B24",
    "E2_D5", "E2_D8", "E2_D12", "E2_D18", "E2_D24",
    "E2_C12",
    # Experiment 3
    "E3_H", "E3_L"
  )
  df |> 
    mutate(
      Trt_Label = case_when(
        # Experiment 3 (LC)
        {{ trt_col }} == "3H"  ~ "E3_H",
        {{ trt_col }} == "3L"  ~ "E3_L",
        
        # Experiment 2 (Remix)
        {{ trt_col }} == "A5"  ~ "E2_B5",
        {{ trt_col }} == "A8"  ~ "E2_B8",
        {{ trt_col }} == "A12" ~ "E2_B12",
        {{ trt_col }} == "A18" ~ "E2_B18",
        {{ trt_col }} == "A24" ~ "E2_B24",
        {{ trt_col }} == "B5"  ~ "E2_D5",
        {{ trt_col }} == "B8"  ~ "E2_D8",
        {{ trt_col }} == "B12" ~ "E2_D12",
        {{ trt_col }} == "B18" ~ "E2_D18",
        {{ trt_col }} == "B24" ~ "E2_D24",
        {{ trt_col }} == "X12" ~ "E2_C12",
        
        # Experiment 1 (OG)
        {{ trt_col }} == "A"   ~ "E1_A",
        {{ trt_col }} == "B"   ~ "E1_B",
        {{ trt_col }} == "C"   ~ "E1_C",
        {{ trt_col }} == "D"   ~ "E1_D",
        {{ trt_col }} == "E"   ~ "E1_E",
        {{ trt_col }} == "F"   ~ "E1_F",
        
        TRUE ~ NA_character_
      ),
      Trt_Label = factor(Trt_Label, levels = trt_levels)
    )
}