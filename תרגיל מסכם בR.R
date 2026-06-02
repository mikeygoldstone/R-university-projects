

library(reader)
library(clipr)
library(dplyr)
library(ggplot2)
library(tidyr)


stroop_data <- stroop_data_1

# נייצר שתי עמודות:
stroop_data <- stroop_data %>%
  mutate(
    correct = response == color,
    round = text == color
  )
## נייצר סיכום הכולל את הנתונים הבאים עבור כל נבדק:
subject_summary_1 = stroop_data%>% group_by(session_id) %>% summarise(num_rounds = max(trial)+1,
                                                                      hard_rounds = sum(round == FALSE),
                                                                      perc_perc =  sum(correct == TRUE) / num_rounds )
# בררו את אחוז הדיוק של הנבדק השני
print(subject_summary_1)
subject_summary_1 =  subject_summary_1 %>% mutate (two_thirds= hard_rounds*1.5 == num_rounds)
subject_summary_2 = subject_summary_1%>% group_by(two_thirds) %>% summarise(bad = mean(perc_perc>1))
print( subject_summary_2)
# יצירת היסטוגרמה
plot_1 <-ggplot(stroop_data, aes(x = response_time)) +
  geom_histogram(binwidth = 100, fill = "grey", color = "blue", alpha = 0.7) +
  labs(title = "התפלגות זמני תגובה - לפני סינון",
       x = "זמן תגובה (מילי שניות)",
       y = "תדירות") +
  theme_minimal()
plot_1 = ggplot(stroop_data, aes(x = response_time)) +
  geom_histogram(binwidth = 100, fill = "grey", color = "blue", alpha = 0.7) +
  labs(title = "התפלגות זמני תגובה - לפני סינון",
       x = "זמן תגובה (מילי שניות)",
       y = "תדירות") +
  xlim(c(0, 5000))
theme_minimal()
print(plot_1)
# ביצוע סינון ראשון
stroop_data_filtered_1 = stroop_data %>% filter(response_time< 3000)
n_filt_row <- nrow(stroop_data) - nrow(stroop_data_filtered_1)
paste0(n_filt_row, " rows were filtered")
print(nrow(stroop_data_filtered_1))
# ביצוע סינון שני
stroop_data_filtered_2 = stroop_data_filtered_1  %>% filter(stroop_data_filtered_1$correct )
print(nrow(stroop_data_filtered_1) == nrow(stroop_data_filtered_2) )   
print(nrow(stroop_data_filtered_2))
#### סינון נבדקים בעייתיים ####
## נרצה להסיר נבדקים שאחוז הדיוק שלהם הוא מתחת ל50%
# נשלוף רשימה של נבדקים בעייתיים
rejected_subjects = subject_summary_1  %>% filter(perc_perc<0.5)%>% pull(session_id)
print(rejected_subjects)
# נבצע את הסינון
print(rejected_subjects %in% stroop_data_filtered_2$session_id)
stroop_data_filtered  <- stroop_data_filtered_2 %>% filter(!(session_id %in% rejected_subjects))
# הדפיסו כמה שורות נמצאות בנתונים
print(nrow(stroop_data_filtered))  


subject_summary_2 <- stroop_data_filtered %>% 
  group_by(session_id, round) %>%  
  summarise(mean_response_time = mean(response_time, na.rm = TRUE), .groups = "drop")  # הוספתי .groups = "drop" למניעת אזהרות

library(tidyr)
wide_stroop_summ_2 <- subject_summary_2 %>% 
  pivot_wider(names_from = round, values_from = mean_response_time)
names(wide_stroop_summ_2)[names(wide_stroop_summ_2) == "TRUE"] <- "congruent"
names(wide_stroop_summ_2)[names(wide_stroop_summ_2) == "FALSE"] <- "incongruent"
wide_stroop_summ_2 <- wide_stroop_summ_2 %>% 
  mutate(diff = incongruent - congruent)

print(head(wide_stroop_summ_2))

# יצירת תרשים המציג את פיזור ערכי ההפרשים
hist_plot <- ggplot(wide_stroop_summ_2, aes(x = diff)) +
  geom_histogram(binwidth = 20, fill = "skyblue", color = "darkblue", alpha = 0.7) +
  labs(title = "התפלגות הפרשי זמני תגובה בין תנאי לא-תואם לתנאי תואם",
       x = "הפרש זמני תגובה (מילישניות)",
       y = "מספר נבדקים") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", size = 1) +
  annotate("text", x = 10, y = max(table(cut(wide_stroop_summ_2$diff, breaks = 20))) * 0.9, 
           label = "קו האפס", color = "red", hjust = 0) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title = element_text(face = "bold")
  )

print(hist_plot)

# חישוב ממוצע ההפרשים
mean_diff <- mean(wide_stroop_summ_2$diff, na.rm = TRUE)
# חישוב סטיית התקן של ההפרשים
sd_diff <- sd(wide_stroop_summ_2$diff, na.rm = TRUE)
print(mean_diff)
print(sd_diff)

error_by_subject <- stroop_data %>%
  group_by(session_id) %>%
  summarise(error_rate = (1 - mean(correct, na.rm = TRUE)) * 100)

# שילוב הנתונים - אחוז טעויות והפרש זמני תגובה
plot_data_1 <- wide_stroop_summ_2 %>%
  left_join(error_by_subject, by = "session_id") %>%
  filter(!is.na(diff), !is.na(error_rate))  
# 1) תרשים - קשר בין אחוז הטעויות להפרש זמני התגובה
plot_errors_vs_rt_diff <- ggplot(plot_data_1, aes(x = error_rate, y = diff)) +
  geom_point(color = "darkblue", size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = "red", linetype = "dashed", se = TRUE) +
  labs(
    title = "הקשר בין אחוז הטעויות להפרש בזמני תגובה",
    x = "אחוז טעויות (%)",
    y = "הפרש זמני תגובה בין תנאים (מילישניות)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray90"),
    panel.grid.minor = element_line(color = "gray95")
  )

# הצגת התרשים הראשון
print(plot_errors_vs_rt_diff)

# 2) תרשים - זמני תגובה ממוצעים בכל תנאי עם סטיית תקן

condition_summary <- data.frame(
  condition = c("תואם ", "לא תואם"),
  mean_rt = c(
    mean(wide_stroop_summ_2$congruent, na.rm = TRUE),
    mean(wide_stroop_summ_2$incongruent, na.rm = TRUE)
  ),
  sd_rt = c(
    sd(wide_stroop_summ_2$congruent, na.rm = TRUE),
    sd(wide_stroop_summ_2$incongruent, na.rm = TRUE)
  )
)

# יצירת תרשים עמודות עם סטיות תקן
plot_rt_by_condition <- ggplot(condition_summary, aes(x = condition, y = mean_rt, fill = condition)) +
  geom_bar(stat = "identity", width = 0.6, position = position_dodge(0.7)) +
  geom_errorbar(
    aes(ymin = mean_rt - sd_rt, ymax = mean_rt + sd_rt),
    width = 0.2,
    position = position_dodge(0.7)
  ) +
  scale_fill_manual(values = c("lightblue", "salmon")) +
  labs(
    title = "זמני תגובה ממוצעים בכל תנאי",
    subtitle = "עם סטיות תקן (מחושב על בסיס ממוצעי הנבדקים)",
    x = "תנאי",
    y = "זמן תגובה ממוצע (מילישניות)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    axis.title = element_text(face = "bold"),
    legend.position = "none"
  )

# הצגת התרשים השני
print(plot_rt_by_condition)

# הוספת טבלה לצד התרשים השני עם פירוט הערכים
condition_summary_table <- condition_summary %>%
  mutate(
    mean_rt = round(mean_rt, 2),
    sd_rt = round(sd_rt, 2)
  )

print(condition_summary_table)

#טעינת טבלאות
subj_data <- bind_rows(stroop_subj_data_part_1, stroop_subj_data_part_2) %>%
  drop_na(session_id)  
subj_data$session_id <- as.numeric(subj_data$session_id) 
wide_stroop_summ_2$session_id <- as.numeric(wide_stroop_summ_2$session_id)

#חיבור עם טבלה מסוכמת
subject_summary_with_subj_data <- left_join(wide_stroop_summ_2, subj_data, by = "session_id")

subject_summary_with_subj_data <- subject_summary_with_subj_data %>%
  mutate(diff = `2` - `1`)  # ודא ששמות העמודות נכונים

site_summary <- subject_summary_with_subj_data %>%
  group_by(Site) %>%
  summarise(
    mean_time_diff = mean(diff, na.rm = TRUE),
    sd_time_diff = sd(diff, na.rm = TRUE),
    n = n()
  )

  

ggplot(site_summary, aes(x = reorder(Site, mean_time_diff), y = mean_time_diff)) +
  geom_bar(stat = "identity", fill = "skyblue", color = "black", alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_time_diff - sd_time_diff, ymax = mean_time_diff + sd_time_diff), width = 0.2) +
  labs(title = "השוואת ממוצעי הפרשי זמני תגובה בין מוסדות",
       x = "מוסד",
       y = "ממוצע הפרש זמן תגובה (מילי שניות)") +
  coord_flip() +  
  theme_minimal(base_size = 14)  
print(site_summary)


