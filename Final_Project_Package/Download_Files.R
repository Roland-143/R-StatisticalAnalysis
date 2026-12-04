# Download the six source files once. Run from the repository folder.
options(timeout=900)
dir.create("data",showWarnings=FALSE)

# stackoverflow_survey_single_response.csv
if(!file.exists("data/stackoverflow_survey_single_response.csv")){
  download.file("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-09-03/stackoverflow_survey_single_response.csv",
                "data/stackoverflow_survey_single_response.csv",mode="wb")
}

# qname_levels_single_response_crosswalk.csv
if(!file.exists("data/qname_levels_single_response_crosswalk.csv")){
  download.file("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-09-03/qname_levels_single_response_crosswalk.csv",
                "data/qname_levels_single_response_crosswalk.csv",mode="wb")
}

# StackOverflow2023.csv
if(!file.exists("data/StackOverflow2023.csv")){
  download.file("https://media.githubusercontent.com/media/StackExchange/Survey/refs/heads/main/packages/archive/2023/results.csv",
                "data/StackOverflow2023.csv",mode="wb")
}

# StackOverflow2024.csv
if(!file.exists("data/StackOverflow2024.csv")){
  download.file("https://media.githubusercontent.com/media/StackExchange/Survey/refs/heads/main/packages/archive/2024/results.csv",
                "data/StackOverflow2024.csv",mode="wb")
}

# StackOverflow2025.csv
if(!file.exists("data/StackOverflow2025.csv")){
  download.file("https://media.githubusercontent.com/media/StackExchange/Survey/refs/heads/main/packages/archive/2025/results.csv",
                "data/StackOverflow2025.csv",mode="wb")
}

# StackOverflow2026.csv
if(!file.exists("data/StackOverflow2026.csv")){
  download.file("https://media.githubusercontent.com/media/StackExchange/Survey/refs/heads/main/packages/archive/2026/survey_results_public.csv",
                "data/StackOverflow2026.csv",mode="wb")
}

