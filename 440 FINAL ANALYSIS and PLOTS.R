library(tidyverse)
options(timeout = 6000)

#clean = read_csv("https://uofi.box.com/shared/static/qyfksudk1ehac9lp5zpa51z22nr1kvxk.csv")
clean = read.csv("C:/Users/omelc/OneDrive/UIUC/1st Year 1st Semester/STAT 440/440 FINAL CLEAN/clean_dataset.csv")

clean = clean |>mutate(any_action = if_any(c(cvm_like, comment, follow, collect, forward, hate), ~ .x)) #explicit action boolean column 

#interactions_clean = read_csv("https://uofi.box.com/shared/static/gftjadexab9l0zy5j19tiqur4i30dm06.csv")
interactions_clean = read_csv("C:/Users/omelc/OneDrive/UIUC/1st Year 1st Semester/STAT 440/440 FINAL CLEAN/interactions_clean.csv")

interactions_clean = interactions_clean |> 
  mutate(any_action = if_any(c(cvm_like, comment, follow, collect, forward, hate), ~ .x))

#video_categories = read_csv("https://uofi.box.com/shared/static/bghpq5h43sntygaodb0y91ndary1p3uc.csv")
video_categories = read_csv("C:/Users/omelc/OneDrive/UIUC/1st Year 1st Semester/STAT 440/440 FINAL CLEAN/video_categories.csv")

#USER DEMOGRAPHIC ANALYSIS 
# I refer to this cheat sheet of stat tests to decide which one to run in a given situation 
#https://leehw.com/crib-sheets/statistical-test-cheat-sheet/

length(unique(interactions_clean$user_id)) #there are 6654 users
#demographic attributes I want to lok at are gender, age, age group, and geographic info 
#compeletion: on average how much of the video did user watch based on watch time
#rate of finishing videos, based on completion boolean 
users = interactions_clean |> group_by(user_id, gender, age, age_group, community_type, city, city_level) |> 
  summarise(views = n(), 
            avg_completion = mean(completion,na.rm = TRUE), 
            finish_rate = mean(finished,na.rm = TRUE), 
            replay_rate = mean(replayed,na.rm = TRUE), 
            skip_rate = mean(quick_skip,na.rm = TRUE), 
            action_rate = mean(any_action,na.rm = TRUE),.groups = "drop")
#sanity check, should match 6654
dim(users)
names(users) 
# 13 user factors 
#"user_id"        "gender"         "age"            "age_group"      "community_type" "city"           "city_level"    
#"views"          "avg_completion" "finish_rate"    "replay_rate"    "skip_rate"      "action_rate"   

#Looking at eplicit engagemtn dist 
explicit_inter = clean |> distinct(user_id, pid, exposed_time, .keep_all = TRUE) |>
  group_by(user_id) |> summarise(
    likes = sum(cvm_like),
    comments = sum(comment),
    follows= sum(follow),
    saves = sum(collect),
    shares = sum(forward),
    dislikes = sum(hate),.groups = "drop") |> pivot_longer(-user_id, names_to ="action", values_to = "count")

head(explicit_inter)

#Users who took any actions at all 
explicit_inter |> group_by(user_id) |> summarise(any = sum(count)> 0) |>
  summarise(users = n(),pct_engaged = round(100 *mean(any),1))
# out of 6654 ppl, only 22.4 % engaged explicitly w vids

yes_engaged = explicit_inter |> group_by(action) |>summarise(total= sum(count)) |>
  mutate(pct_of_actions = round(100 *total/sum(total),1)) |> arrange(desc(total))

yes_engaged
#action   total  pct_of_actions
# likes     2620           56.6
# saves      709           15.3
# follows    600           13  
# comments   320            6.9
# shares     295            6.4
# dislikes    87            1.9



#visually 
ggplot(yes_engaged, aes(x = pct_of_actions, y = reorder(action, pct_of_actions))) +
  geom_col(fill = "dodgerblue4") +
  geom_text(aes(label = paste0(pct_of_actions, "%")), hjust = -0.15, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "What kinds of explicit actions did users take?",
       x = "Share of all explicit actions (%)", y = NULL) +
  theme_minimal() +
  theme(panel.grid = element_blank(), plot.title = element_text(size = 13, hjust = 0.5))

#Age and gender visualization 
users |> count(age_group, gender) |> ggplot(aes(x = n, y = age_group, fill = gender)) + 
  geom_col(position = position_dodge2(reverse = TRUE), key_glyph = "point") +
  labs(x = "Users", y = "Age Group", fill = "Gender", title = "Men outnumber women in every age group" )+ 
  theme_minimal(base_family = "serif") +
  theme(panel.grid = element_blank(),legend.position ="top", 
        plot.title = element_text(face ="bold"),
        legend.justification = "left",
        legend.location = "plot",
        plot.title.position = "plot",
        legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(4, "pt"))+
  scale_fill_manual(values = c(F = "darkred",M ="dodgerblue4"),labels = c(F ="Women", M ="Men")) +
  guides(fill = guide_legend(override.aes = list(shape = 21, size = 5, colour = NA)))

# % breakdown for slides and paper
users |> group_by(gender) |> summarise(proportion = n() / 6654 *100) #36.6% Women and 63.4% men
users |> group_by(age_group) |> summarise(proportion = n() / 6654 *100)
# 20-29           17.4
# 30-39           24.7
# 40-49           11.4
# 50-59           16.6
# 60-69           15.2
# 70-79           14.6

#I want to run a few tests on significance of gender in identifying engagement 
#combining explicit and implicit engagemnt markers into a new table 

user_eng = interactions_clean |>
  group_by(user_id, gender) |>
  summarise(completion = mean(completion, na.rm = TRUE),finished= mean(finished, na.rm = TRUE),
    replayed = mean(replayed, na.rm = TRUE),quick_skip = mean(quick_skip),like = mean(cvm_like),
    comment = mean(comment),follow= mean(follow),collect= mean(collect),
    forward = mean(forward),any_action = mean(any_action),hate = mean(hate),.groups = "drop")

user_eng |>  group_by(gender) |> summarise(number = n(), 
                                           pct_ever_acted = round(100 * mean(any_action > 0),1))
# 23.8% of women and 21.6% of men ever explicitly interacted with the video 
# Chi^2 test to see if the gap is significant, seeing if they're independent 
#H_0: gender and explicit engagement are indep/ v.s. H_a: the two factors are NOT indep 
chisq.test(table(user_eng$gender, user_eng$any_action > 0))
#p-val = 0.04783, at alhpa = 0.05 reject hypothesis, the gap IS significant, let's see which explicit interaction is the 
#most significant, previously i excluded negative explicit interactions aka hate and p-val was 0.06...

users_acted = interactions_clean |> group_by(user_id, gender) |>summarise(
  Likes= any(cvm_like),
  Comments= any(comment),
  Follows = any(follow),
  Saves = any(collect),
  Shares= any(forward),
  Dislikes = any(hate),.groups = "drop") |> mutate(any_action = if_any(Likes:Dislikes, ~ .x))

users_acted |> group_by(gender) |> summarise(pct = round(100*mean(Likes),1))
#F 15.7  M 13.3

#chi2 test and H_O is gender and ____ are independent vs H_a: gender and ____ are NOT independent 
users_acted |> group_by(gender) |> summarise(pct = round(100*mean(Likes),1))  #F 15.7    M 13.3
chisq.test(table(users_acted$gender,users_acted$Likes)) # p-value: 0.007338

users_acted |> group_by(gender) |> summarise(pct = round(100*mean(Comments),1)) #F 3.9   vs. M 3
chisq.test(table(users_acted$gender, users_acted$Comments)) #p-val 0.05756

users_acted |> group_by(gender)|> summarise(pct = round(100*mean(Follows),1))# F 4.5  M 5.1
chisq.test(table(users_acted$gender,users_acted$Follows)) # p-value 0.2434

users_acted |> group_by(gender) |> summarise(pct = round(100 * mean(Saves), 1))# F 6.8 v.s. M 5.2
chisq.test(table(users_acted$gender, users_acted$Saves)) # p-value 0.00978

users_acted |> group_by(gender) |> summarise(pct = round(100 * mean(Shares),1)) #F 4.3  v.s.  M 3.1
chisq.test(table(users_acted$gender,users_acted$Shares)) #p-value 0.01394

users_acted |> group_by(gender) |> summarise(pct = round(100 *mean(Dislikes), 1)) #0.7 both
chisq.test(table(users_acted$gender, users_acted$Dislikes)) #p-value 1 

#look at most explicitly interacted categories, specicifcally category 1 cux it's he most general 
video_cat = clean |> filter(category_level == 1) |> distinct(pid, .keep_all = TRUE) |>
  select(pid, 
         category= category_name_en)|>
  mutate(category= replace_na(category, "uncategorized"))

#interacton for ll categories ==1, left join here 
viewing_cat = clean |> distinct(user_id, pid, exposed_time, .keep_all = TRUE) |>
  select(user_id, pid, gender, cvm_like, comment, follow, collect, forward, hate) |>
  left_join(video_cat, by = "pid")

#per video counting user interactions and proportions 
cat_inter = viewing_cat |> group_by(category) |> summarise(
  views = n(),
  likes= sum(cvm_like),
  comments = sum(comment),
  follows = sum(follow),
  saves = sum(collect),
  shares = sum(forward),
  dislikes = sum(hate), 
  likes_prop = likes/views,
  comments_prop = comments/views,
  follows_prop = follows/views,
  saves_prop = saves/views,
  shares_prop = shares/views,
  dislikes_prop = dislikes/views,
  .groups = "drop") |> filter(views >= 500)


cat_inter |> arrange(desc(views)) |> head(5) 
# TOP VIEWS: films and short plays, funny, gourmet

cat_inter |> arrange(desc(likes_prop)) |> select(category,likes_prop, likes) |> head(5) 
#quadratic (anime) .044 , photography 0.0420, music 0.0316

summary(cat_inter$likes_prop) #mean 0.0211 median 0.020 

cat_inter |> arrange(desc(comments_prop)) |> select(category,comments_prop,comments) |> head(5)
#photography 0.0115, appearance 0.00942, casual vlogs 0.00803

cat_inter |> arrange(desc(follows_prop)) |> select(category,follows_prop, follows) |> head(5) 
#music 0.0113, military 0.0101, legal 0.00792


cat_inter |> arrange(desc(saves_prop)) |> select(category,saves_prop, saves) |> head(5) 
#quadratic (anime) 0.0134, astrology 0.0105, education 0.00941

cat_inter |> arrange(desc(shares_prop)) |> select(category,shares_prop, shares) |> head(5) 
#science 0.00608, astrology 0.00524, car 0.0048

cat_inter |> arrange(desc(dislikes_prop)) |> select(category,dislikes_prop, dislikes) |> head(5) 
#astrology 0.00350, science 0.0024, photography 0.00191

#avg interactions per viode for each category
viewing_cat |> summarise(across(c(cvm_like, comment, follow, collect, forward, hate, ),~ round(1000 * mean(.x), 2)))


#implicit tests: finished, repeated, skipped
user_eng |> group_by(gender) |> summarise(finished = mean(finished)) #F 0.321  M 0.316
t.test(finished ~ gender, data = user_eng) 
#Welch two sample t-test alpha = 0.05, H_0:there is no significance diff between genders 
#H_a: there is significant difference between genders
#at p-val = 0.443 fail to reject H_o

user_eng |> group_by(gender) |> summarise(replayed = mean(replayed)) #F .108  M .103
t.test(replayed ~ gender, data = user_eng)
#same conclusion and test as finished test above, p-val here is 0.1658

user_eng |> group_by(gender) |> summarise(quick_skip = mean(quick_skip)) #F 0.228   M  0.212
t.test(quick_skip ~ gender, data = user_eng)
#p-value 0.003827 (95% CI is 0.005239, 0.02725)there is a significance difference between men and women
#when it comes to skip rate women skip more videos than men 

#Next demographic factor is age
user_eng = user_eng |>left_join(select(users, user_id, age, age_group, city_level, community_type), by = "user_id")

user_eng |>group_by(age_group) |>summarise(users = n(),across(c(
  completion, finished, replayed, quick_skip, any_action), ~ round(100 * mean(.x), 2)))

user_eng |> group_by(age_group) |> summarise(across(c(completion, quick_skip, replayed, any_action), mean)) |>
  pivot_longer(-age_group, names_to = "metric", values_to = "rate") |>
  mutate(metric = factor(metric,
                         levels = c("completion","quick_skip","replayed","any_action"),
                         labels = c("Avg. completion", "Quick skip","Replayed", "Any explicit engagement"))) |>
  ggplot(aes(x = age_group, y = rate, group = metric)) +
  geom_line(color = "dodgerblue4") +
  geom_point(color = "dodgerblue2") +
  facet_wrap(~ metric, nrow = 2, scales = "free_y") + scale_y_continuous(labels = scales::percent) +
  labs(title = "Completion and replays rise with age, while quick skips fall", x = "Age group", y = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 50, hjust = 1),plot.title = element_text(size = 13,hjust = 0.5))


#Test time!!! ANOVA 
#H_0: mean completion is the same throuhgout every age group 
#H_a: mean completion is NOT the same thouhgout every age group 

completion_aov = aov(data = user_eng, completion ~ age_group)
summary(completion_aov) #pr(>F) = 2.26e-08!!
TukeyHSD(completion_aov) 
#pairs that have p_adj<0.05: (50-59, 20-29) (60-69, 20-29), (70-79, 20-29), 
#(60-69, 30-39), (70-79, 30-39), (60-69, 40-49), (70-79, 40-49)
user_eng |> group_by(age_group) |> summarise(completion = round(100*mean(completion),1))
#age_group completion
# 20-29           45.7
# 30-39           46.9
# 40-49           46.8
# 50-59           48.8
# 60-69           50.1
# 70-79           51 

#H_0: mean replay is the same throughout every age group 
#H_a: mean replay is NOT the same throughout every age group 
replay_aov = aov(data = user_eng, replayed ~ age_group)
summary(replay_aov) #pr(>F) = <2e-16
TukeyHSD(replay_aov) 
#pairs that have p_adj<0.05: (50-59, 20-29) (60-69, 20-29), (70-79, 20-29), (50-59, 30-39)
#(60-69, 30-39), (70-79, 30-39), (50-59, 40-49), (60-69, 40-49), (70-79, 40-49)
user_eng |> group_by(age_group) |> summarise(replayed = round(100*mean(replayed),1))
#age_group replayed
# 20-29          8.3
# 30-39          9  
# 40-49          8.8
# 50-59         12.3
# 60-69         12.3
# 70-79         12.8

#H_0: mean skips is the same throughout every age group 
#H_a: mean skips is NOT the same throughout every age group 
skip_aov = aov(data = user_eng, quick_skip ~ age_group)
summary(skip_aov) #pr(>F) = 1.21e-06
TukeyHSD(skip_aov) 
#pairs that have p_adj<0.05: (50-59, 20-29) (60-69, 20-29), (70-79,20-29), (70-79, 30-39)
user_eng |> group_by(age_group) |> summarise(skip = round(100*mean(quick_skip),1))
#age_group  skip
# 20-29      24.3
# 30-39      22.5
# 40-49      22.5
# 50-59      20.5
# 60-69      20.6
# 70-79      19.5

#H_0: mean explicit actions is the same throughout every age group 
#H_a: mean explicit actions is NOT the same throughout every age group 
action_aov = aov(data = user_eng, any_action ~ age_group)
summary(action_aov) #pr(>F) = 0.0358
TukeyHSD(action_aov) 
#pairs that have p_adj<0.05: none
#since there are no pairs, ill also run kruskal-wallis whihc doesnt assume normality likee tukey
kruskal.test(any_action ~ age_group, data = user_eng)
#p-val = 0.0.7823 so explicit engagemtn does not differ by age 
user_eng |> group_by(age_group) |> summarise(action = round(100*mean(any_action),1))
#age_group action
# 20-29        4.1 
# 30-39        3.1
# 40-49        2.9
# 50-59        4.2
# 60-69        3.8
# 70-79        3.8

#H_0: mean finished videos is the same throughout every age group 
#H_a: mean finished videos is NOT the same throughout every age group 
finished_aov = aov(data = user_eng, finished ~ age_group)
summary(finished_aov) #pr(>F) = 4.08e-13
TukeyHSD(finished_aov) 
#pairs that have p_adj<0.05: (50-59, 20-29) (60-69, 20-29), (70-79, 20-29), (50-59, 30-39)
#(60-69, 30-39), (70-79, 30-39),(60-69, 40-49), (70-79, 40-49)

user_eng |> group_by(age_group) |> summarise(finish = round(100*mean(finished),1))
#age_group finish
# 20-29       28.3
# 30-39       30.1
# 40-49       30.8
# 50-59       33.3
# 60-69       35  
# 70-79       34.6



#Moving on to geographic demographics 
#To make yabels easier and have a 1-6 scale instead of 0-5 that R poecesses wierdly labels are back 
#takig out unknowns, cuz no useful info really can be derived from that
user_city = user_eng |> filter(!is.na(city_level)) |> mutate(city_level = factor(city_level, levels = 0:5,
                             labels = c("New 1st","1st","2nd","3rd","4th","5th")))

user_city |> count(city_level)
# city_level     n
# New 1st      733
# 1st          295
# 2nd          994
# 3rd         1548
# 4th         1588
# 5th         1490

#H_0:mean is the same for every city lvl
#H_a: at least one city tier has a different mean aka mena is not the same for every city lvl 

completion_city = aov(data = user_city,completion ~ city_level)
summary(completion_city) #PR(>F) 0.00299
TukeyHSD(completion_city) # pairs that have p_adj < 0.05: (2, New 1), (5, 2)
user_city |> group_by(city_level) |> summarise(completion = round(100*mean(completion),1))
#city_level completion
# New 1st          46.5
# 1st              45.8
# 2nd              49.8
# 3rd              48.9
# 4th              48.4
# 5th              47  


finished_city = aov(data = user_city, finished ~ city_level)
summary(finished_city) #Pr(>F) 0.0283
kruskal.test(finished ~ city_level, data = user_city)# p-val= 0.03867
TukeyHSD(finished_city)#no pairs
user_city |> group_by(city_level) |> summarise(finish = round(100*mean(finished),1))
#  city_level finish
# New 1st      30.5
# 1st          30  
# 2nd          33.4
# 3rd          32.4
# 4th          32.2
# 5th          30.7

replay_city = aov(data = user_city, replayed ~ city_level)
summary(replay_city) #Pr(>F) = 0.00453
TukeyHSD(replay_city) # pairs that have p-val < 0.05: (2,1), (4,2), (5,2)
user_city |> group_by(city_level) |> summarise(replayed = round(100*mean(replayed),1))
#city_level replayed
# New 1st        10.4
# 1st             8.8
# 2nd            12.2
# 3rd            10.6
# 4th            10.2
# 5th             9.9


skip_city = aov(data = user_city, quick_skip ~ city_level)
summary(skip_city) #PR(>F)= 0.00424
kruskal.test(quick_skip ~ city_level, data = user_city) #p-val = 0.1747
TukeyHSD(skip_city) # pairs (2,1), (3,1), (4,1), (5,1)
user_city |> group_by(city_level) |> summarise(skip = round(100*mean(quick_skip),1))
#city_level  skip
# New 1st     23.2
# 1st         25.8
# 2nd         21.4
# 3rd         20.8
# 4th         21.5
# 5th         21.8


action_city = aov(data = user_city, any_action ~ city_level)
summary(action_city) #Pr(>F) 0.709
kruskal.test(any_action ~ city_level, data = user_city) #p-val 0.04374
TukeyHSD(action_city) # no pairs
user_city |> group_by(city_level) |> summarise(action = round(100*mean(any_action),1))
# city_level action
# New 1st       3.3
# 1st           3.6
# 2nd           3.5
# 3rd           3.7
# 4th           3.9
# 5th           3.3

user_city |>
  group_by(city_level) |>summarise(across(c(completion, quick_skip, replayed, any_action), mean)) |>
  pivot_longer(-city_level, names_to = "metric", values_to = "rate") |>mutate(metric = factor(metric,
                         levels = c("completion", "quick_skip", "replayed", "any_action"),
                         labels = c("Avg. completion", "Quick skip", "Replayed", "Any explicit engagement"))) |>
  ggplot(aes(x = city_level, y = rate, group = metric)) +
  geom_line(color = "dodgerblue4") +
  geom_point(color = "dodgerblue2") +
  facet_wrap(~ metric, nrow = 2, scales = "free_y") + scale_y_continuous(labels = scales::percent) +
  labs(title = "Engagement metrics by city tier", x = "City tier", y = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle =50, hjust = 1),
        plot.title = element_text(size =13, hjust = 0.5))

#Looking at age and city-level to see if city tier is meaningful holding age constant
completion_age_city = aov(data = user_city, completion ~ age_group + city_level)
summary(completion_age_city)
#               Df Sum Sq Mean Sq F value   Pr(>F)    
#age_group      5    2.3  0.4547   8.806 2.43e-08 ***
#city_level     5    0.8  0.1614   3.126  0.00803 ** 
#Residuals   6637  342.7  0.0516                       


finished_age_city = aov(data = user_city, finished ~ age_group + city_level)
summary(finished_age_city)
#               Df Sum Sq Mean Sq F value   Pr(>F)    
#age_group      5    4.0  0.7912  13.444 4.52e-13 ***
#city_level     5    0.6  0.1233   2.096   0.0629 .  
#Residuals   6637  390.6  0.0588 


replay_age_city = aov(data = user_city, replayed ~ age_group + city_level)
summary(replay_age_city)

#               Df Sum Sq Mean Sq F value  Pr(>F)    
#age_group      5   2.35  0.4694  18.478 < 2e-16 ***
#city_level     5   0.44  0.0889   3.498 0.00369 ** 
#Residuals   6637 168.58  0.0254  

skip_age_city = aov(data = user_city, quick_skip ~ age_group + city_level)
summary(skip_age_city)

#               Df Sum Sq Mean Sq F value   Pr(>F)    
#age_group      5   1.67  0.3345   7.098 1.25e-06 ***
#city_level     5   0.62  0.1243   2.638   0.0217 *  
#Residuals   6637 312.78  0.0471 

action_age_city = aov(data = user_city, any_action ~ age_group + city_level)
summary(action_age_city)

#    Df Sum Sq Mean Sq F value Pr(>F)  
#age_group      5   0.16 0.03236   2.377 0.0365 *
#city_level     5   0.05 0.01024   0.752 0.5843  
#Residuals   6637  90.34 0.01361    

#The other binned variable is community_type, repeating the same steps for engagement and community_type
#also checking the effect of community_type are truly meaningful holding age constant 

#removing unknown becasuse its not useful for interpretation 
user_comm = user_eng |> filter(community_type != "unknown")
user_comm |> count(community_type)
# community_type     n
# rural           2228
# town             686
# urban area      1324

summary(aov(data = user_comm, completion ~ community_type)) # Pr(>F) =0.00236
user_comm |> group_by(community_type) |> summarise(completion = round(100*mean(completion),1))
#community_type completion
# rural                48.4
# town                 47.5
# urban area           45.7

summary(aov(data = user_comm, completion ~ age_group + community_type))
#                  Df Sum Sq Mean Sq F value   Pr(>F)    
#age_group         5   1.96  0.3920   7.944 1.84e-07 ***
#community_type    2   0.44  0.2194   4.446   0.0118 *  
#Residuals      4230 208.71  0.0493 

summary(aov(data = user_comm, finished ~ community_type)) # Pr(>F) =0.012
user_comm |> group_by(community_type) |> summarise(finished = round(100*mean(finished),1))
#community_type finished
# rural              31.7
# town               31.9
# urban area         29.4

summary(aov(data = user_comm, finished ~ age_group + community_type))
#                  Df Sum Sq Mean Sq F value   Pr(>F)    
#age_group         5   3.08  0.6155  11.151 1.07e-10 ***
#community_type    2   0.35  0.1767   3.202   0.0408 *  
#Residuals      4230 233.46  0.0552 


summary(aov(data = user_comm, replayed ~ community_type)) # Pr(>F) = 0.0087
user_comm |> group_by(community_type) |> summarise(replayed = round(100*mean(replayed),1))
#community_type replayed
# rural              10.4
# town               10.5
# urban area          8.9

summary(aov(data = user_comm, replayed ~ age_group + community_type))
#                  Df Sum Sq Mean Sq F value Pr(>F)    
#age_group         5   1.91  0.3829  17.429 <2e-16 ***
#community_type    2   0.15  0.0728   3.314 0.0365 *  
#Residuals      4230  92.93  0.0220  

summary(aov(data = user_comm, quick_skip ~ community_type)) # Pr(>F) = 0.000569
user_comm |> group_by(community_type) |> summarise(quick_skip = round(100*mean(quick_skip),1))
#community_type quick_skip
# rural              21.2
# town               22.5
# urban area         24.1

summary(aov(data = user_comm, quick_skip ~ age_group + community_type))
#                  Df Sum Sq Mean Sq F value  Pr(>F)    
#age_group         5   1.46 0.29180   6.151 1.1e-05 ***
#community_type    2   0.56 0.28105   5.925 0.00269 ** 
#Residuals       4230 200.66 0.04744 


summary(aov(data = user_comm, any_action ~ community_type)) # Pr(>F) = 0.327
user_comm |> group_by(community_type) |> summarise(any_action = round(100*mean(any_action),1))
#community_type any_action
# rural              3.5
# town               3.9
# urban area         4.2

summary(aov(data = user_comm, any_action ~ age_group + community_type))
#                 Df Sum Sq Mean Sq F value Pr(>F)
#age_group         5   0.11 0.02233   1.643  0.145
#community_type    2   0.03 0.01546   1.137  0.321
#Residuals      4230  57.48 0.01359  

#Filer Bubble Exploration, which is a ratio of # categories a user sees/all categories w interctions accounted for 
total_cats = clean |> filter(category_level == 1) |> pull(category_id) |> n_distinct() #36 total pool of categories lvl 1 

filter_bubble = clean |> filter(category_level == 1) |> group_by(user_id) |> summarise(
  n_categories= n_distinct(category_id),
  n_interacted = n_distinct(category_id[any_action]),
  n_liked = n_distinct(category_id[cvm_like]),        
  n_hated = n_distinct(category_id[hate]),
  filter_bubble = n_categories / total_cats,
  share_interacted = n_interacted / total_cats, 
  share_hated = n_hated/total_cats, 
  share_liked = n_liked/ total_cats) |> 
  left_join(select(users,user_id, views,  gender, city_level, community_type), by = "user_id")

filter_bubble |> filter(n_interacted == 1) |> summarise(count = n()) #948 users interacted in one category
filter_bubble |> filter(n_interacted == 2) |> summarise(count = n()) #262 users interacted in 2 categories
filter_bubble |> filter(n_interacted == 3) |> summarise(count = n()) #118 users interacted in 3 categories 
max(filter_bubble$n_interacted) #20 categries is max fr one user 
filter_bubble |> filter(n_interacted == 20) # all 20 interactions were likes 

# filter bubble comaparison of engagemtn for ppl who interacted and thos who didnt 
bubble_users = filter_bubble |> mutate(group = if_else(n_interacted > 0, "Interacted", 
                                                      "Never interacted"))
head(bubble_users)
bubble_users |> group_by(group) |>summarise(users = n(),
            mean_bubble = round(mean(filter_bubble),3),
            median_bubble = round(median(filter_bubble),3))

#group            users mean_bubble median_bubble
# Interacted        1491       0.297         0.278
# Never interacted  5163       0.195         0.139

#test time again, i want to compare filter bubble fr the interacting and non interacting ppl
#H_0: filter bbl is the same for both groups v.s. H_a: filter bbl is NOT the same for both groups 
wilcox.test(filter_bubble ~ group, data = bubble_users) #p-val < 2.2e-16, is it due to more views?

bubble_users |> group_by(group) |> summarise(watched = mean(views))

ggplot(bubble_users, aes(x = filter_bubble, y = group)) +
  geom_boxplot(fill = "dodgerblue2", alpha = 0.6, width = 0.5) +
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Share of all categories seen, by explicit engagement",
       x = "Share of the 36 categories seen", y = NULL) +
  theme_minimal() +
  theme(plot.title = element_text(size = 13, hjust = 0.5))

bubble_users |> group_by(group) |> summarise(watched = median(views))
#group            watched
# Interacted            20
# Never interacted       9

bubble_users |> group_by(group) |> summarise(watched = mean(views))
#group            watched
# Interacted          30.9
# Never interacted    16.1

#avg and median show that ppl who interacted saw double the videos
#holding the # of views constant rechecking the inteacted v.s. not interacted hypothesis 
#H_0: holding views constant filter bbl is the same for both groups v.s 
#H_a: holding views constant filter_bubble is NOT the same for both groups
summary(aov(filter_bubble ~ log(views)+group, data = bubble_users)) # P-val 0.00916


#to compare it directly, binning the #of views, the algorithm university used did NOT learn from input
bubble_users |> mutate(views_group = cut(views,breaks = c(0, 10, 20, 40, Inf),
                                         labels = c("1-10", "11-20", "21-40", "41+"))) |>
  group_by(views_group, group) |>
  summarise(users = n(), 
            median_bubble = round(median(filter_bubble), 3), 
            .groups = "drop")
 


