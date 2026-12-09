library(tidyverse)
library(tuber)
library(rvest)
library(httr)
library(readxl)

ads <- read_xlsx('../data/superbowl_ads_new.xlsx')

all_ids <- raw_data$youtube_url %>% 
  str_remove_all('https://www.youtube.com/watch') %>% 
  str_remove('\\?v=') %>% 
  str_subset('NA', negate = TRUE)

all_ids

api_key = 'AIzaSyBt0wrDpL29578RK6KgaDsr-vnRVVHHP6k' 

get_youtube_data <- function(ids_in, 
                             query_type = 'statistics'){
  
  url_in <- modify_url('https://www.googleapis.com/youtube/v3/videos', 
                       query = list('part' = query_type,
                                    'id' = paste(ids_in, 
                                                 collapse = ','),
                                    'key' = api_key)
  )
  
  out_content <- content(GET(url_in), 
                         as = 'parsed', 
                         type = 'application/json')
  
  if(query_type == 'statistics'){
    
    out_content$items %>% 
      enframe() %>% 
      unnest_wider(value) %>% 
      unnest_wider(statistics) %>% 
      janitor::clean_names()
    
  }
}

get_youtube_details <- function(ids_in){
  
  url_in <- modify_url('https://www.googleapis.com/youtube/v3/videos', 
                       query = list('part' = 'snippet',
                                    'id' = paste(ids_in, 
                                                 collapse = ','),
                                    'key' = api_key)
  )
  out_content <- content(GET(url_in), 
                         as = 'parsed', 
                         type = 'application/json')
  
  out_content$items %>% 
    enframe() %>% 
    unnest_wider(value) %>% 
    unnest_wider(snippet) %>% 
    janitor::clean_names()
}

get_youtube_duration <- function(ids_in){
  
  url_in <- modify_url('https://www.googleapis.com/youtube/v3/videos', 
                       query = list('part' = 'contentDetails',
                                    'id' = paste(ids_in, 
                                                 collapse = ','),
                                    'key' = api_key)
  )
  out_content <- content(GET(url_in), 
                         as = 'parsed', 
                         type = 'application/json')
  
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
    hours   = str_match(duration, '(\\d+)H')[, 2] %>% as.numeric() %>% replace_na(0),
    minutes = str_match(duration, '(\\d+)M')[, 2] %>% as.numeric() %>% replace_na(0),
    seconds = str_match(duration, '(\\d+)S')[, 2] %>% as.numeric() %>% replace_na(0),
    duration_seconds = hours * 3600 + minutes * 60 + seconds
  ) %>% 
  select(id, duration_iso = duration, duration_seconds)

all_vid_stats <- list(
  all_ids[1:50],
  all_ids[51:100],
  all_ids[101:150],
  all_ids[151:200],
  all_ids[201:250],
  all_ids[250:length(all_ids)]
) %>% 
  map_dfr(get_youtube_data)

all_vid_details <- list(
    all_ids[1:50],
    all_ids[51:100],
    all_ids[101:150],
    all_ids[151:200],
    all_ids[201:250],
    all_ids[250:length(all_ids)]
    ) %>% 
  map_dfr(get_youtube_details)

clean_details <- all_vid_details %>% 
  hoist(thumbnails, 
        thumbnail = list('standard', 'url')) %>% 
  select(id, published_at, title:category_id, -tags, -thumbnails)

combo_vid <- all_vid_stats %>% 
  left_join(clean_details, by = 'id') %>% 
  left_join(all_vid_durations, by = 'id') %>% 
  select(-name)

all_youtube <- ads %>% 
  mutate(id = str_remove(youtube_url, 'https://www.youtube.com/watch') %>% 
           str_remove('\\?v=')) %>% 
  left_join(combo_vid) %>% 
  mutate(across(view_count:comment_count, as.integer)) 

#write_csv(all_youtube, '../data/youtube.csv')

all_youtube %>% 
  glimpse()

