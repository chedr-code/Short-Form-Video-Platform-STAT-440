# STAT 440 Final Project Data Cleaning

#I upload the githuh repo csv and rmd finished files to BOX for reproducibility 
library(tidyverse)
library(dplyr)
library(polyglotr)
library(httr2)

interactions = read_csv('https://uofi.box.com/shared/static/06kmkd7nrhsya4eio5gn0tbkpbqi6z1w.csv')

#the dataset is a combination of integers, logical operators and characters
interactions |> select(category_id, title, tag_name, click, gender) |> slice_sample(n=7)

#using the translated dataframe to transform tag_name and tittle into eng

categories = read_csv('https://uofi.box.com/shared/static/fdwbv3ri99kgnlhy42fqu277wwn4ms8r.csv')

#there are 6 category ids that have multiple desciptions 
duplicates = categories |> count(category_id) |> filter(n > 1) |> pull(category_id)

categories |> filter(category_id %in% duplicates) #indentical, actually dupes

#joining the tables on categories cn -> en 

joined = interactions |> full_join(categories, by = "category_id")

#there are identical dupes, removing those bfeore joining 

clean_categories = categories |> distinct(category_id, .keep_all = TRUE)

joined = interactions |> full_join(clean_categories, by = "category_id")

head(joined)

#joining the translated dataset and un-traslated using full jooin on category ids

df_translated = head(joined) |> mutate(text_en = google_translate(
  title,
  source_language = "zh",
  target_language = "en"))

#looking at the translated titles to cross check them with the index list of .txt #files
df_translated
#pid is the foreign key for the translated text 

#the translated ttitles are in a .txt. file each, which corresponds to the video #ids (pid) so here I'm testing a one iteration of the video with 36548 id 

base_url = "https://fi.ee.tsinghua.edu.cn/datasets/short-video-dataset/title_en/title_en/"

# Username and password listed of the univeritiy's github repo
user = readline("Username: ")
pass = askpass::askpass("Password: ")  

#uring the base url and changing the ending to access the 36548 pid video #translation 
resp = request(paste0(base_url, "36548.txt")) |> req_auth_basic(user, pass) |>
  req_perform()
#200 is returning if request goes through I did this because I kept getting errors #of all sort ://///
resp_status(resp)                          
resp_body_string(resp, encoding = "UTF-8")

#function to use a pid in the dataset and access the translation
get_title = function(pid) {
  tryCatch({
    request(paste0(base_url, pid, ".txt")) |>
      req_auth_basic(user, pass) |>
      req_retry(max_tries = 3) |>
      req_perform() |>
      resp_body_string(encoding = "UTF-8") |>
      str_squish()
  }, error = function(e) NA_character_)
}
#how many english titles are there? seems to be 31497 unique ones ... bruh 
pids <- unique(joined$pid)
length(pids)

#again to make sure nothing is trippig up in the MEGA translation 
user = readline("Username: ")
pass = askpass::askpass("Password: ")  

# since pids repeat per user and interaction, making sure only unique ones are looked at
#chunking the requests because original processing time was ove 2hrs, reduced to ~40 minutes here 
pids <- unique(joined$pid)
length(pids)

dir.create("title_chunks", showWarnings = FALSE)

build_req <- function(pid) {
  request(paste0(base_url, pid, ".txt")) |>
    req_auth_basic(user, pass)
}

extract_title <- function(r) {
  if (inherits(r, "httr2_response")) {
    str_squish(resp_body_string(r, encoding = "UTF-8"))
  } else {
    NA_character_
  }
}

#translations saving into a table, essentially  making a pid dictionary 
fetch_titles <- function(ids) {
  reqs  <- map(ids, build_req)
  resps <- req_perform_parallel(reqs, on_error = "continue",
                                max_active = 8, progress = TRUE)
  tibble(pid = ids, title_en = map_chr(resps, extract_title))
}


chunks <- split(pids, ceiling(seq_along(pids) / 1000))
for (i in seq_along(chunks)) {
  f <- sprintf("title_chunks/titles_chunk_%03d.csv", i)
  if (file.exists(f)) next                       
  message("Chunk ", i, " of ", length(chunks))
  write_csv(fetch_titles(chunks[[i]]), f)
}

#all separate chunks are added to one dictionary 
titles_en <- list.files("title_chunks", pattern = "titles_chunk_", full.names = TRUE) |>
  map_dfr(read_csv, col_types = cols(pid = col_double(), title_en = col_character()))

#missing items are reiterated over, to aviod NAs in the pid dictionary 
missing <- titles_en |> filter(is.na(title_en)) |> pull(pid)
length(missing)

if (length(missing) > 0) {
  retry <- fetch_titles(missing)
  titles_en <- titles_en |> rows_update(retry, by = "pid")}

sum(is.na(titles_en$title_en))

#saving the pid and translations into a new csv, uploaded to BOX for reproducibility 

write_csv(titles_en, "titles_en.csv")

#joining at LAST
n_before <- nrow(joined)
joined <- joined |> left_join(titles_en, by = "pid")
stopifnot(nrow(joined) == n_before)

head(joined)
#title and category translated 

#city name and category are last things to be translated 
#no file for them, so I will use the polyglot library aka google trnaslate 
#since these are ategorical varibles, consistency in translation 
#should be sufficient for binning and visualizaiton L8r on 

interactions = read_csv('https://uofi.box.com/shared/static/06kmkd7nrhsya4eio5gn0tbkpbqi6z1w.csv')
categories = read_csv('https://uofi.box.com/shared/static/fdwbv3ri99kgnlhy42fqu277wwn4ms8r.csv')
titles = read_csv('https://uofi.box.com/shared/static/k2krckeacib4nf0meem1r15zb4b1hocz.csv')

#joining the scraped category translations with the untranslated interactions table via category_id
clean_categories = categories |> distinct(category_id, .keep_all = TRUE)

joined = interactions |> full_join(clean_categories, by = "category_id")

final = joined |> full_join(titles, by = 'pid') |> select(user_id, pid, author_id, category_id, category_level.x, parent_id.x, root_id.x, exposed_time, author_fans_count, watch_time, duration, cvm_like,click, comment, follow, collect, forward, hate, tag_name, p_hour, p_date, gender, age, mod_price, fre_city, fre_community_type, fre_city_level, category_level.y,parent_id.y, root_id.y, category_name_en, title_en )

head(final)

#translation of tags, city name, city lvl and community type that were not provided by the university
#translation function, again chunking as before to expedite the process
translate_chunked <- function(vals, file, chunk_size = 100) {
  vals <- unique(na.omit(vals))
  done <- if (file.exists(file)) read_csv(file, col_types = "cc") else tibble(src = character(), en = character())
  todo <- setdiff(vals, done$src)
  if (length(todo) == 0) return(done)
  chunks <- split(todo, ceiling(seq_along(todo) / chunk_size))
  out <- list(done)
  for (i in seq_along(chunks)) {
    message(format(Sys.time(), "%H:%M:%S"), "  chunk ", i, " of ", length(chunks))
    res <- tryCatch(
      tibble(src = chunks[[i]],
             en  = google_translate(chunks[[i]], source_language = "zh", target_language = "en")),
      error = function(e) { message("  failed: ", conditionMessage(e)); NULL }
    )
    if (!is.null(res)) {
      out[[length(out) + 1]] <- res
      write_csv(bind_rows(out), file)   
    }
  }
  bind_rows(out)
}
#using the translated dictionary, fre_city, fre_community_type, fre_city_level and tag_name are being 
#translated 
city_lu       <- translate_chunked(final$fre_city,"city_lookup.csv")
community_lu  <- translate_chunked(final$fre_community_type, "community_lookup.csv")
level_lu      <- translate_chunked(final$fre_city_level,"level_lookup.csv")
tag_lu        <- translate_chunked(final$tag_name,  "tag_lookup.csv")   

#renaming the columns, and joining the translations to the dataset 
final2 <- final |>
  left_join(rename(tag_lu,tag_name = src, tag_en = en),                  
            by = "tag_name") |>
  left_join(rename(city_lu,fre_city = src, city = en),                    
            by = "fre_city") |>
  left_join(rename(community_lu,fre_community_type = src, community_type = en), 
            by = "fre_community_type") |>
  left_join(rename(level_lu,fre_city_level = src, city_level = en),        
            by = "fre_city_level")

#sanity check 
stopifnot(nrow(final2) == nrow(final))

#saving this step before final cleaning and reformatting 
write_csv(final2, "final2_translated.csv")

#selecting manuaally the order i want columns in and excluding chinese text cuz its been translated 

clean = final2 |> select(user_id, pid, author_id, category_id,category_level.x, category_level.y, category_name_en, title_en, tag_en, parent_id.x, parent_id.y, root_id.x, root_id.y, author_fans_count, exposed_time, watch_time, duration, cvm_like,click, comment, follow, collect, forward, hate, p_hour, p_date, gender, age, mod_price, community_type, city_level, city ) 

#0 new first tier
# 1 first tier

clean <- clean |>
  mutate(city_level = recode_values(
    str_to_lower(city_level),
    "new first-tier cities" ~ 0L,
    "first tier cities"     ~ 1L,
    "second tier cities"    ~ 2L,
    "third tier cities"     ~ 3L,
    "fourth tier cities"    ~ 4L,
    "fifth tier cities"     ~ 5L,
    default = NA_integer_
  ),
  
  #combining na and unknown together 
  community_type = recode_values(
    str_to_lower(community_type), 
    "rural" ~ "rural", 
    "town" ~ "town", 
    "urban area" ~ "urban area", 
    default = NA_character_
  ), 
  #standardizing everything to be in lower case and p_date to be date format
  category_name_en = str_to_lower(category_name_en), 
  title_en = str_to_lower(title_en), 
  tag_en = str_to_lower(tag_en), 
  city = str_to_lower(city), 
  p_date = ymd(p_date)
  )

#because I used full join (i was nervous to miss inputs since it took 7 hrs) i now have rows with missing #info; 189 observations 
clean |> summarise(no_user=sum(is.na(user_id)),no_pid=sum(is.na(pid)))
n_b4 = nrow(clean)
clean = clean |> filter(!is.na(user_id), !is.na(pid)) #removing those N/As
n_b4 - nrow(clean) #sanity check; should be 189 

#another peril of joins was the duplication on category_level.x/y, parent_id.x/y and root_id.x/y
#checking that they're identical and not N/A before subbing out the y for x so there are no duplicates
for (v in c("category_level", "parent_id", "root_id")) {
  x = clean[[paste0(v, ".x")]]; y = clean[[paste0(v, ".y")]]
  stopifnot(identical(is.na(x), is.na(y)), all(x == y, na.rm = TRUE))}

clean = clean |>
  select(-ends_with(".y")) |>
  rename_with(~ sub("\\.x$", "", .x), ends_with(".x"))

#for the ethods in the report to know the limitations of google translate                                   
n_distinct(str_to_lower(tag_lu$en))                 
tag_lu |> count(en) |> filter(n > 1) |> nrow() 

#OKAY we're almost done here, the worst is over (hoepfuly ....)
#removing duplicates, which the RAW dataset has 104,519 of....
clean = clean |> distinct()
nrow(clean) #688643 final size to report

#to think about demogrpahic visualization 
clean |> count(gender) #F 251015, M 437628
clean |> count(age)  #20-40 seems to be largest demographic, best if binned for visualization in the app
clean = clean |>
  mutate(age_group = cut(age, breaks = c(19, 29, 39, 49, 59, 69, 79),
                         labels = c("20-29", "30-39", "40-49", "50-59", "60-69", "70-79")))

clean |> count(community_type) #a lot of N/A's
clean = clean |> mutate(community_type = replace_na(community_type, "unknown"))
clean |> count(city_level)
clean |> count(category_level)                 

#since my 3 reasearch questions focus on engagement I need to define it this is explicit 
engagement = c("click", "cvm_like", "comment", "follow", "collect", "forward", "hate")

# i need it to be binary and not have missing values
clean |> summarise(across(all_of(engagement), ~ paste(sort(unique(.x)), collapse = ", ")))
colSums(is.na(clean[engagement]))

#the exposed time is not datetime yet, checking the range sanitycheck
clean = clean |> mutate(exposed_time = as_datetime(exposed_time, tz = "Asia/Shanghai"))
range(clean$exposed_time)

#for the app the hour and date in datetme format are separated now 
clean = clean |> mutate(view_date = as_date(exposed_time),
                        view_hour = hour(exposed_time))

#my kaeys are use, video, and engagement based an 
key = c("user_id", "pid", "exposed_time")
tag_cat_cols = c("tag_en", "category_id", "category_level", "category_name_en", "parent_id", "root_id")

#p_date and p_hour and binning the same video twice when the video is on a hour bound for example
clean |>
  group_by(user_id, pid, exposed_time) |>
  filter(n_distinct(p_hour) > 1 | n_distinct(p_date) > 1) |>
  distinct(user_id, pid, exposed_time, p_date, p_hour)

#interactions dataset w/o tags aka words, just user and author info, not video details 
interactions_clean = clean |>
  select(-all_of(tag_cat_cols), -p_date, -p_hour) |>
  distinct()
#sanitycheck
stopifnot(nrow(interactions_clean) == nrow(distinct(clean, across(all_of(key)))))

#okay now for the things I need to have ready for the app, slides and paper
#video-tags, now cleaned and wiht dropped missing values this is scraped from irl videos
#so this is the self-identified tags by the authors 
video_tags = clean |> distinct(pid, tag_en) |> filter(!is.na(tag_en))

#video categories info, again this was coded manually by the un, so separate from the "true" tags
video_categories = clean |>distinct(pid, category_id, 
                                    category_level, category_name_en, parent_id, root_id)

#enagagement feature engineering: Explicit and Implicit
#implicit is based on watch time, so ratio is the amount spent on one video by the user
#it the video looped, as the platform does automatically, then it's recorder, engagemtn score increases
#finished is when video is capped at the duration duh 
# 0-3 seconds is considered the decision period for our brains to process, so anything below 3 seconds is 
#a quick skip, basically skipped right away 
# N_action is counting positive explicit engagement its out of 5 
# if no explicit action, then any_action column will detect the lack of input
interactions_clean = interactions_clean |> mutate(
  watch_ratio = if_else(duration > 0, watch_time/duration, NA_real_), 
  completion  = pmin(watch_ratio, 1),                                   
  finished    = watch_ratio >= 1,                                         
  replayed    = watch_ratio > 1.5,                                          
  quick_skip  = watch_time < 3,                                           
  n_actions   = cvm_like + comment + follow + collect + forward,          
  any_action  = n_actions > 0                                         
)

#cleaned data dims for METHODS 
c(rows = nrow(clean),
  viewings = nrow(interactions_clean),
  users = n_distinct(clean$user_id),
  videos = n_distinct(clean$pid),
  creators = n_distinct(clean$author_id))

#quick avgs for engagement summary and definitions for paper demographic summary
interactions_clean |>
  summarise(mean_completion = mean(completion, na.rm = TRUE),
            pct_finished    = mean(finished, na.rm = TRUE),
            pct_replayed    = mean(replayed, na.rm = TRUE),
            pct_quick_skip  = mean(quick_skip, na.rm = TRUE),
            pct_any_action  = mean(any_action, na.rm = TRUE))

#saving a finished csv to use for reproducibility to avoid the 7hrs processing time ......
#rfile for me to keep formatting and csv to link for BOX 
saveRDS(clean, "clean_dataset.rds")
saveRDS(interactions_clean, "interactions_clean.rds")
saveRDS(video_tags, "video_tags.rds")
saveRDS(video_categories, "video_categories.rds")
write_csv(clean, "clean_dataset.csv")
write_csv(interactions_clean, "interactions_clean.csv")
write_csv(video_tags, "video_tags.csv")
write_csv(video_categories, "video_categories.csv")

#Cleaning for the Shiny app,since only city names are given I have to find the coordinates for visualization 
library(maps)
data(world.cities)

#gettign city names, and coordinates for cities in China 
china_coords = world.cities |> filter(country.etc == "China") |> mutate(city = str_to_lower(name)) |>
  distinct(city, .keep_all = TRUE) |> select(city, lat, lng = long)

head(china_coords)

interactions_clean |> group_by(city) |> summarise(count = n()) #360 cities 

city_users = interactions_clean |> distinct(user_id, city) |> count(city, name = "users")

#missed cities, first identified, then checking what % of cities were actually found to see if the non-translated are a big loss
misssed = city_users |> anti_join(china_coords, by = "city") |> arrange(desc(users))

sum(city_users$users[city_users$city %in% china_coords$city]) /sum(city_users$users)
#~ 80% matched, I want at least %85!

fix_city = function(x) {
  x = str_remove_all(x, "'")
  x = recode(x,
             "texas" = "dezhou",              
             "qiandongnan miao and dong autonomous prefecture" = "kaili",
             "dali bai autonomous prefecture" = "dali",
             "liangshan yi autonomous prefecture" = "xichang",
             "wenshan zhuang and miao autonomous prefecture" = "wenshan", 
             "sunshine" = "rizhao", 
             "hongkong" = "hong kong",  
             "north sea" = "beihai", 
             "silver" = "baiyin", 
             "black river" = "heihe", 
             "white mountain" = "baishan", 
             "yellowstone" = "huangshi",
             "central defender" = "zhongwei", 
             "guest" = "laibin", 
             "matsubara" = "songyuan",
             "well-being" = "ankang", 
             "east" = "dongfang", 
             "wu zhong" = "wuzhong", 
             "kashgar region" = "kashi",
             "qianxinan buyi and miao autonomous prefecture" = "xingyi",
             "qiannan buyi and miao autonomous prefecture" = "duyun",
             "honghe hani and yi autonomous prefecture" = "mengzi",
             "bayingolin mongolian autonomous prefecture" = "korla",
             "aksu region" = "aksu",
             "chuxiong yi autonomous prefecture" = "chuxiong",
             "hinggan league" = "ulanhot",
             "hotan area" = "hotan",
             "ili kazakh autonomous prefecture" = "yining",
             "linxia hui autonomous prefecture" = "linxia",
             "enshi tujia and miao autonomous prefecture" = "enshi",
             "yanbian korean autonomous prefecture" = "yanji",
             "xishuangbanna dai autonomous prefecture" = "jinghong")
  str_remove(x, " (.*autonomous prefecture|city|prefecture)$")
}

#re-running the same coem as beefore and using fix_city function 
china_coords = world.cities |> filter(country.etc == "China") |>
  mutate(city_key = fix_city(str_to_lower(name))) |>
  distinct(city_key, .keep_all = TRUE) |>
  select(city_key, lat, lng = long)
city_users = interactions_clean |> distinct(user_id, city) |> count(city, name = "users") |>
  mutate(city_key = fix_city(city))

#finding the trnalated % w the fix
sum(city_users$users[city_users$city_key %in% china_coords$city_key]) / sum(city_users$users)
#86% and manual translation takes a WHILE, so stopping here 

#I want the map to shop top 3 categories for the cities hovered over
cat1 = video_categories |> filter(category_level.x == 1) |> distinct(pid, .keep_all = TRUE) |> select(pid,
                                                                                                    category = category_name_en)

top_cats = interactions_clean |> left_join(cat1, by = "pid") |> filter(!is.na(category)) |>
  count(city, category) |> group_by(city) |> slice_max(n, n = 3, with_ties = FALSE) |>summarise(
    top_categories = paste(category, collapse = ", "))

#the info i want the map to show for each city is gender, age below 50, since this set is skewed right
#completion adn skip rate and is action was taken, since whne runnignnhypothesis test these wee the categories outlined as significant
city_summary = interactions_clean |>
  group_by(user_id, gender, age, city, city_level)|> summarise(
    completion = mean(completion, na.rm = TRUE),
    skip = mean(quick_skip, na.rm = TRUE),
    acted = any(any_action), 
    .groups = "drop") |> group_by(city, city_level) |>
  summarise(
    users = n(),
    pct_women = round(100 * mean(gender == "F")),
    pct_men = round(100 * mean(gender == "M")),
    pct_under50 = round(100 * mean(age < 50)),             
    completion = round(100 * mean(completion), 1),
    skip = round(100 * mean(skip), 1),
    pct_acted = round(100 * mean(acted), 1), 
    .groups = "drop") |> left_join(top_cats, by = "city") |> mutate(city_key = fix_city(city)) |>
  inner_join(china_coords, by = "city_key")

write_csv(city_summary, "city_summary.csv")

#I create this for plots, but the app also needs this users info so I'm just reiterating for ETL documentation:)
users = interactions_clean |>
  group_by(user_id, gender, age, age_group, community_type, city, city_level) |>
  summarise(views = n(),
            avg_completion = mean(completion, na.rm = TRUE),
            finish_rate = mean(finished, na.rm = TRUE),
            replay_rate = mean(replayed, na.rm = TRUE),
            skip_rate = mean(quick_skip, na.rm = TRUE),
            action_rate = mean(any_action, na.rm = TRUE), .groups = "drop")

nrow(users) #should be 6654

#filter buble from analysis portion, to see what % of categories users see
total_cats = n_distinct(cat1$category)
total_cats #should be 36

filter_bubble = interactions_clean |>
  left_join(cat1,by = "pid") |>
  filter(!is.na(category)) |>
  group_by(user_id) |>
  summarise(n_categories = n_distinct(category),
            filter_bubble = n_categories/total_cats)

app_users = users |> left_join(filter_bubble, by = "user_id")
names(app_users)

write_csv(app_users,"app_users.csv")


#To satusfy the search function and avoid repetition i content, i'm kaing a video centric exploration button

app_videos = interactions_clean |>left_join(cat1, by = "pid") |> group_by(pid, title_en, category, duration) |> summarise(views = n(),
            completion = round(100*mean(completion,na.rm = TRUE),1),
            skip = round(100*mean(quick_skip,na.rm = TRUE), 1),
            likes = sum(cvm_like),
            saves = sum(collect),
            shares = sum(forward),
            comments = sum(comment), 
            .groups = "drop") |>
  mutate(category = replace_na(category, "uncategorized"))

write_csv(app_videos,"app_videos.csv")

