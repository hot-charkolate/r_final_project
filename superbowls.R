
## Libraries -------------
library(tidyverse)
library(tuber)
library(rvest)
library(httr)
library(plotly)
library(purrr)
library(rlang)
##----------------------------

# Import data and OG Github code ------------
raw_data <- read_csv("https://raw.githubusercontent.com/fivethirtyeight/superbowl-ads/main/superbowl-ads.csv")

all_ids <-raw_data$youtube_url %>% 
  str_remove_all("https://www.youtube.com/watch") %>% 
  str_remove("\\?v=") %>% 
  str_subset("NA", negate = TRUE)

all_ids

api_key = "AIzaSyBt0wrDpL29578RK6KgaDsr-vnRVVHHP6k"

get_youtube_data <- function(ids_in, query_type = "statistics"){
  
  url_in <- modify_url("https://www.googleapis.com/youtube/v3/videos", 
                     query = list(
                       "part" = query_type,
                       "id" = paste(ids_in, collapse=","),
                       "key" = api_key)
  )
  out_content <- content(GET(url_in), as = "parsed", type = "application/json")
  
  if(query_type == "statistics"){
    out_content$items %>% 
      enframe() %>% 
      unnest_wider(value) %>% 
      unnest_wider(statistics) %>% 
      janitor::clean_names()
    
  }
}

get_youtube_details <- function(ids_in){
  
  url_in <- modify_url("https://www.googleapis.com/youtube/v3/videos", 
                       query = list(
                         "part" = "snippet",
                         "id" = paste(ids_in, collapse=","),
                         "key" = api_key)
  )
  out_content <- content(GET(url_in), as = "parsed", type = "application/json")
  
  out_content$items %>% 
    enframe() %>% 
    unnest_wider(value) %>% 
    unnest_wider(snippet) %>% 
    janitor::clean_names()
}

get_youtube_duration <- function(ids_in){
  
  url_in <- modify_url("https://www.googleapis.com/youtube/v3/videos", 
                       query = list(
                         "part" = "contentDetails",
                         "id" = paste(ids_in, collapse=","),
                         "key" = api_key)
  )
  out_content <- content(GET(url_in), as = "parsed", type = "application/json")
  
  out_content$items %>% 
    enframe() %>% 
    unnest_wider(value) %>% 
    unnest_wider(contentDetails) %>% 
    janitor::clean_names() %>% 
    select(id, duration)
}

all_vid_durations <- all_ids %>% 
  split(ceiling(seq_along(all_ids) / 50)) %>% 
  map_dfr(get_youtube_duration) %>% 
  mutate(
    hours   = str_match(duration, "(\\d+)H")[, 2] %>% as.numeric() %>% replace_na(0),
    minutes = str_match(duration, "(\\d+)M")[, 2] %>% as.numeric() %>% replace_na(0),
    seconds = str_match(duration, "(\\d+)S")[, 2] %>% as.numeric() %>% replace_na(0),
    duration_seconds = hours * 3600 + minutes * 60 + seconds
  ) %>% 
  select(id, duration_iso = duration, duration_seconds)

all_vid_stats <- list(
  all_ids[1:50],
  all_ids[51:100],
  all_ids[101:150],
  all_ids[151:200],
  all_ids[201:length(all_ids)]
) %>% 
  map_dfr(get_youtube_data)

all_vid_details <- list(
    all_ids[1:50],
    all_ids[51:100],
    all_ids[101:150],
    all_ids[151:200],
    all_ids[200:length(all_ids)]
    ) %>% 
  map_dfr(get_youtube_details)

clean_details <- all_vid_details %>% 
  hoist(thumbnails, 
        thumbnail = list("standard", "url")) %>% 
  select(id, published_at, title:category_id, -tags, -thumbnails)

combo_vid <- all_vid_stats %>% 
  left_join(clean_details, by = "id") %>% 
  left_join(all_vid_durations, by = "id") %>% 
  select(-name)

all_youtube <- raw_data %>% 
  mutate(id = str_remove(youtube_url, "https://www.youtube.com/watch") %>% 
           str_remove("\\?v=")) %>% 
  left_join(combo_vid) %>% 
  mutate(across(view_count:comment_count, as.integer)) 

write_csv(all_youtube, "youtube.csv")

all_youtube %>% 
  glimpse()
#------------------------------------------------------------------------------

# Read in Data and continue to clean ---------------

youtube <- read_csv("data/youtube.csv")

ggplot(youtube, aes(x = year, y = duration_seconds)) + 
  geom_point() +
  geom_smooth() +
  facet_wrap(~ product)


## --------------------------------------------------


# General Info paragraph:
  

# Tab 1: Possibly a map with location of each Superbowl with number of adds of each brand
  ## leader board with Video of most likes, comments, views ets. 


# Tab 2: Success of ads: Changes in stock market of companies used in ads before, likes and views based on themes


# Tab 3: linear regressions of ad "themes" and video length over time by category using tabs------

  ## Plot 1: Brand abundance over time 
  youtube_count <- youtube %>% group_by(product, year, brand) %>% 
  mutate("count" = n())

  counts <- ggplot(youtube_count, aes(x = year, y = count)) +
    geom_point(alpha = 0.5, aes(color = brand)) + 
    geom_smooth(se = F) +
    facet_wrap(~ product) +
    theme_classic(base_size = 15, base_family = "serif") +
    theme(plot.title = element_text(hjust = 0.5, face = "bold", 
                                    size = 20), 
          axis.title = element_text(size = 18), 
          legend.position = "none") +
    labs(
      x = " Year", 
      y = "Number of Ads", 
      title = "Superbowl Ad Abundance"
    ) 
  
  ggplotly(counts)

 ## Plot 2: change in duration over time 
    
    duration <- ggplot(youtube, aes(x = year, y = duration_seconds)) + 
      geom_point(alpha = 0.5, aes(color = brand)) +
      geom_smooth(se = FALSE) + 
      facet_wrap(~ product, nrow = 4, ncol = 3) +
      geom_hline(
        yintercept = c(30, 60),
        linetype = "dashed"
      ) + 
      theme_classic(base_size = 15, base_family = "serif") +
      theme(plot.title = element_text(hjust = 0.5, 
                                      face = "bold", 
                                      size = 20), 
            axis.title = element_text(size = 18), 
            legend.position = "none") +
      labs( 
        x = "Year", 
        y = "Ad Duration (Seconds)", 
        title = "Trends in Superbowl Ad Duration")
    
    ggplotly(duration) 

    ## Plot 3: Trends in animal = TRUE over time 
      ### Rename columns to fit plot better 
    youtube <- youtube %>% rename(sex = "use_sex", 
                                  Quick_Product_Placement = "show_product_quickly")
      
      ### function for all future plots 
           
            plot_trend <- function(data, theme) {
              plot_data <- data %>% 
                group_by(product, year, brand) %>% 
                summarise(count = sum(.data[[theme]], na.rm = TRUE), .groups = "drop") 
              
              plot <- ggplot(plot_data, aes(x = year, y = count)) + 
                geom_point(alpha = 0.7, aes(color = brand)) + 
                geom_smooth() + 
                facet_wrap(~ product, nrow = 4, ncol = 3) +
                theme_classic(base_size = 15, base_family = "serif") +
                theme(
                  plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
                  axis.title = element_text(size = 18), 
                  legend.position = "none"
                ) +
                labs(
                  x = "Year", 
                  y = "Ad Count"
                ) + 
                ggtitle(rlang::englue("Use of {{theme}} in Advertisement"))
              
              ggplotly(plot)
            }
            
            plot_trend(youtube, "animals")
            
            ## Overall plot
            overall_trend <- function(data, theme) {
              plot_data <- data %>% 
                group_by(brand, product, year) %>% 
                summarise(count = sum(.data[[theme]], na.rm = TRUE), .groups = "drop") 
              
              overall_plot <- ggplot(plot_data, aes(x = year, y = count)) + 
                geom_point(alpha = 0.7, aes(color = brand)) + 
                geom_smooth() + 
                theme_classic(base_size = 15, base_family = "serif") +
                theme(
                  plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
                  axis.title = element_text(size = 18), 
                  legend.position = "none"
                ) +
                labs(
                  x = "Year", 
                  y = "Ad Count"
                ) + 
                ggtitle(rlang::englue("Use of {{theme}} in Advertisement"))
              
              ggplotly(overall_plot)
            }
            
            
            overall_trend(youtube, "animals")
            
    ## Plot 4: Trends in funny = TRUE over time 

            plot_trend(youtube, "funny")
            overall_trend(youtube, "funny")
            
    ## Plot 5: Trends in patriotic = TRUE over time
            plot_trend(youtube, "patriotic")
            overall_trend(youtube, "patriotic")
  
    ## Plot 6: Trends in celebrity = TRUE over time
            plot_trend(youtube, "celebrity")
            overall_trend(youtube, "celebrity")

    ## Plot 7: Trends in danger = TRUE over time
            plot_trend(youtube, "danger")
            overall_trend(youtube, "danger")

    ## Plot 8: Trends in use_sex = TRUE over time
            plot_trend(youtube, "sex")
            overall_trend(youtube, "sex")

    ## Plot 9: Trends in show_product_quickly = TRUE over time
            plot_trend(youtube, "Quick_Product_Placement")
            overall_trend(youtube, "Quick_Product_Placement")

#---------


# Tab 4:Documentation/ methods 


