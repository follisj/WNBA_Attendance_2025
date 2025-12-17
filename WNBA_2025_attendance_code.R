## load packages
library(tidyverse)
library(ggh4x)
library(gt)
library(gtExtras)

#####################

####  Create Data Set

#####################

#### using csv files downloaded from acrossthetimeline.com

teams <- c("ATL","CHI","CON","IND","NY","WSH",
           "DAL","GS","LV","LA","MIN","PHX","SEA")
att_2025 <- data.frame()
for(i in 1:length(teams)) {
  x.dat <- read.csv(paste0(teams[i],"_2025.csv"))
  x.dat <- x.dat %>% mutate(Team = teams[i])
  att_2025 <- rbind(att_2025, x.dat)
}

teams <- c("ATL","CHI","CON","IND","NY","WSH",
           "DAL","LV","LA","MIN","PHX","SEA") # remove GS
att_2024 <- data.frame()
for(i in 1:length(teams)) {
  x.dat <- read.csv(paste0(teams[i],"_2024.csv"))
  x.dat <- x.dat %>% mutate(Team = teams[i])
  att_2024 <- rbind(att_2024, x.dat)
}

att_2023 <- data.frame()
for(i in 1:length(teams)) {
  x.dat <- read.csv(paste0(teams[i],"_2023.csv"))
  x.dat <- x.dat %>% mutate(Team = teams[i])
  att_2023 <- rbind(att_2023, x.dat)
}

att_2022 <- data.frame()
for(i in 1:length(teams)) {
  x.dat <- read.csv(paste0(teams[i],"_2022.csv"))
  x.dat <- x.dat %>% mutate(Team = teams[i])
  att_2022 <- rbind(att_2022, x.dat)
}

attendance_all <- rbind(
  att_2025 %>% 
    mutate(Season=2025),
  att_2024 %>% 
    mutate(Season=2024),
  att_2023 %>% 
    mutate(Season=2023),
  att_2022 %>%
    mutate(Season=2022)
) %>% mutate(
  Opponent=case_when(
    Opponent=="Atlanta Dream" ~ "ATL",
    Opponent=="Chicago Sky" ~ "CHI",
    Opponent=="Connecticut Sun" ~ "CON",
    Opponent=="Dallas Wings" ~ "DAL",
    Opponent=="Golden State Valkyries" ~ "GS",
    Opponent=="Indiana Fever" ~ "IND",
    Opponent=="Las Vegas Aces" ~ "LV",
    Opponent=="Los Angeles Sparks" ~ "LA",
    Opponent=="Minnesota Lynx" ~ "MIN",
    Opponent=="New York Liberty" ~ "NY",
    Opponent=="Phoenix Mercury" ~ "PHX",
    Opponent=="Seattle Storm" ~ "SEA",
    Opponent=="Washington Mystics" ~ "WAS",
    TRUE ~ Opponent
  )
)

med.att.x <- attendance_all %>%
  filter(Season==2025) %>%
  group_by(Team) %>%
  summarize(median=median(Attendance))

# Arena capacity data from wikipedia

wiki.tab.x <- (read_html(url) %>%
                 html_nodes("table") %>%
                 html_table())[[3]] %>%
  drop_na() %>%
  rename(team.name=Team) %>%
  mutate(Team=c("ATL","CHI","CON","IND","NY","WSH",
                "DAL","GS","LV","LA","MIN","PHX","SEA")) %>%
  mutate(Capacity=str_replace(Capacity,"\\[a]","")) %>%
  mutate(Capacity=as.numeric(str_replace(Capacity,",","")))

wiki.tab.x <- wiki.tab.x %>%
  left_join(med.att.x) %>%
  mutate(label=paste0(team.name,"\n",
                      Arena,
                      "\nArena Capacity: ",
                      format(Capacity,big.mark=",")
  )
  )

# team colors, ordered by 2025 median attendance

team.colors.x <- data.frame(
  Team = c("ATL","CHI","CON","DAL","GS","IND","LV","LA","MIN","NY","PHX","SEA","WSH"),
  colors = c("#C8102E","#418FDE","#FC4C02","#C4D600","#AD96DC",
             "#041E42","#010101","#702F8A","#236192",
             "#010101","#CB6015","#2C5234","#C8102E")) %>%
  left_join(med.att.x) %>%
  arrange(1/median)

# labels for facet plots

team_labels.x <- as_labeller(
  c(`Atlanta Dream`=wiki.tab.x$label[wiki.tab.x$team.name=="Atlanta Dream"],
    `Chicago Sky`=wiki.tab.x$label[wiki.tab.x$team.name=="Chicago Sky"],
    `Connecticut Sun`=wiki.tab.x$label[wiki.tab.x$team.name=="Connecticut Sun"],
    `Dallas Wings`=wiki.tab.x$label[wiki.tab.x$team.name=="Dallas Wings"],
    `Golden State Valkyries`=wiki.tab.x$label[wiki.tab.x$team.name=="Golden State Valkyries"],
    `Indiana Fever`=wiki.tab.x$label[wiki.tab.x$team.name=="Indiana Fever"],
    `Las Vegas Aces`=wiki.tab.x$label[wiki.tab.x$team.name=="Las Vegas Aces"],
    `Los Angeles Sparks`=wiki.tab.x$label[wiki.tab.x$team.name=="Los Angeles Sparks"],
    `Minnesota Lynx`=wiki.tab.x$label[wiki.tab.x$team.name=="Minnesota Lynx"],
    `New York Liberty`=wiki.tab.x$label[wiki.tab.x$team.name=="New York Liberty"],
    `Phoenix Mercury`=wiki.tab.x$label[wiki.tab.x$team.name=="Phoenix Mercury"],
    `Seattle Storm`=wiki.tab.x$label[wiki.tab.x$team.name=="Seattle Storm"],
    `Washington Mystics`=wiki.tab.x$label[wiki.tab.x$team.name=="Washington Mystics"]
  ))

#####################

####  Create Table

#####################

team.cols <- c("#C8102E","#418FDE","#FC4C02","#C4D600","#AD96DC",
               "#041E42","#010101","#702F8A","#236192",
               "#010101","#CB6015","#2C5234","#C8102E")

wnba.png.logos <- c(
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/ATL.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/CHI.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/CONN.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/DAL.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/GS.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/IND.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/LV.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/LA.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/MIN.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/NY.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/PHX.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/SEA.png",
  "https://raw.githubusercontent.com/follisj/WNBA_Attendance/main/logos/WSH.png"
)

wnba_att_tab_2025 <- attendance_all %>% 
  group_by(Team,Season) %>%
  summarize(avg.att=round(mean(Attendance),0),sd.att=round(sd(Attendance),1)) %>%
  ungroup() %>%
  pivot_wider(names_from=Season,values_from=c(avg.att,sd.att)) %>%
  left_join(wiki.tab.x %>% select(team.name,Team,Capacity)) %>%
  arrange(team.name) %>%
  mutate(Team=team.name,team.cols=team.cols,image=wnba.png.logos) %>%
  select(-team.name) %>%
  gt() %>%
  tab_spanner(
    label="Season",
    columns=c(avg.att_2022,sd.att_2022,avg.att_2023,sd.att_2023,
              avg.att_2024,sd.att_2024,avg.att_2025,sd.att_2025)
  ) %>%
  gt_merge_stack(col1=avg.att_2022,col2=sd.att_2022,
                 font_size = c("15px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  gt_merge_stack(col1=avg.att_2023,col2=sd.att_2023,
                 font_size = c("16px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  gt_merge_stack(col1=avg.att_2024,col2=sd.att_2024,
                 font_size = c("17px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  gt_merge_stack(col1=avg.att_2025,col2=sd.att_2025,
                 font_size = c("17px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  cols_move(
    columns = image,
    after=Team
  ) %>%
  cols_move(
    columns = Team,
    after=image
  ) %>%
  tab_style(
    style = "padding-left:12px;padding-right:20px;",
    locations = cells_body(columns = c(Capacity))
  ) %>%
  tab_style(
    style = "padding-left:15px;",
    locations = cells_body(columns = c(image))
  ) %>%
  tab_style(
    style = "padding-right:20px;",
    locations = cells_body(columns = c(Team))
  ) %>%
  tab_style(
    style = "padding-left:12px;padding-right:20px;",
    locations = cells_column_labels(columns = c(Capacity))
  ) %>%
  tab_style(
    style = cell_text(size=px(18)),
    locations = cells_body(columns = Team)
  ) %>%
  cols_label(
    Team="",
    avg.att_2022="2022",
    avg.att_2023="2023",
    avg.att_2024="2024",
    avg.att_2025="2025",
    Capacity=md("Arena<br>Capacity<br>(2025)"),
    image=""
  ) %>%
  cols_hide(team.cols) %>%
  text_transform(
    locations=cells_body(columns=image),
    fn=function(x) {
      web_image(
        url=x,
        height=35
      )
    }
  ) %>%
  tab_header(
    title=html("WNBA Home Attendance")
  ) %>%
  gt_highlight_rows(fill="#F1F1F1") %>%
  tab_style(
    style=cell_text(color=from_column("team.cols")),
    locations=cells_body(columns=everything())
  ) %>%
  
  tab_style(
    style=cell_text(color="black",
                    weight="normal"),
    locations=cells_body(columns=Capacity)
  ) %>%
  tab_options(
    table.background.color = "#F1F1F1",
    column_labels.background.color = "#F1F1F1",
    heading.background.color = "#F1F1F1",
    heading.border.bottom.color = "#F1F1F1",
    table.border.top.color = "#F1F1F1",
    heading.title.font.size=px(24),
    heading.padding=px(5)
  )

gtsave(wnba_att_tab_2025,"wnba_att_tab_2025.png")


#####################

####  Create Boxplot

#####################

attendance_all %>%
  filter(Season==2025) %>%
  left_join(wiki.tab.x %>% select(Team,team.name)) %>%
  left_join(med.att.x) %>%
  mutate(team.name=fct_reorder(team.name,1/median),
         Team=fct_reorder(Team,1/median)) %>%
  ggplot(aes(team.name,Attendance))+
  geom_boxplot(aes(color=Team),width=.35,size=.5)+
  ggrepel::geom_text_repel(data=. %>% 
                             filter(Season==2025) %>% 
                             group_by(Team) %>% slice_max(Attendance,n=2) %>%
                             mutate(Attendance=ifelse(Team == "GS" | Team == "IND",NA,Attendance)) %>%
                             mutate(Opponent = ifelse(Team=="CON" & Attendance < 10000,NA,Opponent)),
                           aes(label=Opponent),hjust=-.5,vjust=-.5) +
  geom_point(aes(col=Team),size=2)+
  geom_vline(aes(xintercept=team.name,col=Team),lty=3,alpha=.5)+
  geom_label(aes(y=-3000,label=team.name,col=Team),hjust=0,size=5.5)+
  scale_y_continuous(sec.axis=dup_axis(),expand=c(0,0),limits=c(-3200,22500),
                     breaks=c(5000,10000,15000,20000),labels=c(5000,10000,15000,20000))+
  scale_color_manual(values=c(team.colors.x$colors))+
  scale_fill_manual(values=c(team.colors.x$colors))+
  labs(title="2025 WNBA Home Attendance by Team\n",
  )+
  theme_minimal()+
  theme(legend.position="none",
        plot.title=element_text(size=20,hjust=.5),
        plot.subtitle=element_text(size=15,hjust=.5),
        plot.caption=element_text(size=10,hjust=.5),
        axis.title=element_blank(),
        axis.text.y=element_blank(),
        axis.text.x=element_text(size=15),
        plot.background=element_rect(fill="#F0F0F0"),
        panel.grid.major.x=element_line(color="gray80"),
        plot.margin=margin(1,1,1,1,"cm"))+
  coord_flip()

ggsave("2025_home_attendance.png",width=10,height=10,dpi=320)

#####################

####  Create Faceted Boxplots

#####################

attendance_all %>%
  left_join(wiki.tab.x %>% select(Team,team.name)) %>%
  left_join(med.att.x) %>%
  left_join(team.colors.x %>% select(Team,colors)) %>%
  mutate(team.name=fct_reorder(team.name,1/median)) %>%
  mutate(Team=fct_reorder(Team,1/median)) %>%
  ggplot(aes(Attendance,as.factor(Season),group=Season))+
  geom_boxplot(aes(col=Team),width=.35)+
  geom_point(aes(col=Team))+
  ggrepel::geom_text_repel(data=. %>% 
                             group_by(Team,Season) %>%
                             slice_max(Attendance,n=2),
                           aes(x=Attendance,label=Opponent),hjust=.75,
                           max.overlaps=4)+
  
  scale_color_manual(values=team.colors.x$colors)+
  xlim(0,21000)+
  labs(
    title="WNBA Attendance by Team",
    subtitle="2022 - 2025"
  )+
  facet_wrap2(.~team.name,nrow=4,labeller=team_labels.x,
              strip = strip_themed(
                background_x = list(element_rect(fill = "#AD96DC"),
                                    element_rect(fill = "#041E42"),
                                    element_rect(fill = "#010101"),
                                    element_rect(fill = "#702F8A"),
                                    element_rect(fill = "#2C5234"),
                                    element_rect(fill = "#CB6015"),
                                    element_rect(fill = "#010101"),
                                    element_rect(fill = "#236192"),
                                    element_rect(fill = "#FC4C02"),
                                    element_rect(fill = "#418FDE"),
                                    element_rect(fill = "#C4D600"),
                                    element_rect(fill = "#C8102E"),
                                    element_rect(fill = "#C8102E")
                                    
                )))+
  theme_bw()+
  theme(legend.position="none",
        strip.text.x = element_text(color="#F1F1F1",size=15),
        plot.title=element_text(size=24,hjust=.5),
        plot.subtitle=element_text(size=18,hjust=.5),
        axis.title=element_blank(),
        axis.text = element_text(size=12,face="bold"),
        plot.background = element_rect(fill = "#F1F1F1"),
        plot.margin=margin(1,1,1,1,"cm"))

ggsave("wnba_attendance_22_25.png",width=15,height=15,units="in")


#####################

####  Excluding Indiana

#####################

attendance_noind <- rbind(
  att_2025 %>% 
    filter(Opponent != "Indiana Fever") %>%
    mutate(Season=2025),
  att_2024 %>%
    filter(Opponent != "Indiana Fever") %>%
    mutate(Season=2024),
  att_2023 %>% 
    mutate(Season=2023),
  att_2022 %>%
    mutate(Season=2022)
) %>% mutate(
  Opponent=case_when(
    Opponent=="Atlanta Dream" ~ "ATL",
    Opponent=="Chicago Sky" ~ "CHI",
    Opponent=="Connecticut Sun" ~ "CON",
    Opponent=="Dallas Wings" ~ "DAL",
    Opponent=="Golden State Valkyries" ~ "GS",
    Opponent=="Indiana Fever" ~ "IND",
    Opponent=="Las Vegas Aces" ~ "LV",
    Opponent=="Los Angeles Sparks" ~ "LA",
    Opponent=="Minnesota Lynx" ~ "MIN",
    Opponent=="New York Liberty" ~ "NY",
    Opponent=="Phoenix Mercury" ~ "PHX",
    Opponent=="Seattle Storm" ~ "SEA",
    Opponent=="Washington Mystics" ~ "WAS",
    TRUE ~ Opponent
  )
)

med.att.x.noind <- attendance_noind %>%
  filter(Season==2025) %>%
  group_by(Team) %>%
  summarize(median=median(Attendance))


wiki.tab.x.noind <- (read_html(url) %>%
                       html_nodes("table") %>%
                       html_table())[[3]] %>%
  drop_na() %>%
  rename(team.name=Team) %>%
  mutate(Team=c("ATL","CHI","CON","IND","NY","WSH",
                "DAL","GS","LV","LA","MIN","PHX","SEA")) %>%
  mutate(Capacity=str_replace(Capacity,"\\[a]","")) %>%
  mutate(Capacity=as.numeric(str_replace(Capacity,",","")))

wiki.tab.x.noind <- wiki.tab.x.noind %>%
  left_join(med.att.x.noind) %>%
  mutate(label=paste0(team.name,"\n",
                      Arena,
                      "\nArena Capacity: ",
                      format(Capacity,big.mark=",")
  )
  )



team.colors.x.noind <- data.frame(
  Team = c("ATL","CHI","CON","DAL","GS","IND","LV","LA","MIN","NY","PHX","SEA","WSH"),
  colors = c("#C8102E","#418FDE","#FC4C02","#C4D600","#AD96DC",
             "#041E42","#010101","#702F8A","#236192",
             "#010101","#CB6015","#2C5234","#C8102E")) %>%
  left_join(med.att.x.noind) %>%
  arrange(1/median)





#####################

####  Create Table

#####################

wnba_att_tab_no_ind_2025 <- attendance_noind %>% 
  group_by(Team,Season) %>%
  summarize(avg.att=round(mean(Attendance),0),sd.att=round(sd(Attendance),1)) %>%
  ungroup() %>%
  pivot_wider(names_from=Season,values_from=c(avg.att,sd.att)) %>%
  left_join(wiki.tab.x.noind %>% select(Team,team.name,Capacity)) %>%
  arrange(team.name) %>%
  mutate(Team=team.name,team.cols=team.cols,image=wnba.png.logos) %>%
  select(-team.name) %>%
  gt() %>%
  tab_spanner(
    label="Season",
    columns=c(avg.att_2022,sd.att_2022,avg.att_2023,sd.att_2023,
              avg.att_2024,sd.att_2024,avg.att_2025,sd.att_2025)
  ) %>%
  gt_merge_stack(col1=avg.att_2022,col2=sd.att_2022,
                 font_size = c("15px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  gt_merge_stack(col1=avg.att_2023,col2=sd.att_2023,
                 font_size = c("16px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  gt_merge_stack(col1=avg.att_2024,col2=sd.att_2024,
                 font_size = c("17px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  gt_merge_stack(col1=avg.att_2025,col2=sd.att_2025,
                 font_size = c("17px","13px"),
                 palette=c("gray20","gray40"),
                 font_weight=c("normal","normal")) %>%
  cols_move(
    columns = image,
    after=Team
  ) %>%
  cols_move(
    columns = Team,
    after=image
  ) %>%
  tab_style(
    style = "padding-left:12px;padding-right:20px;",
    locations = cells_body(columns = c(Capacity))
  ) %>%
  tab_style(
    style = "padding-left:15px;",
    locations = cells_body(columns = c(image))
  ) %>%
  tab_style(
    style = "padding-right:20px;",
    locations = cells_body(columns = c(Team))
  ) %>%
  tab_style(
    style = "padding-left:12px;padding-right:20px;",
    locations = cells_column_labels(columns = c(Capacity))
  ) %>%
  tab_style(
    style = cell_text(size=px(18)),
    locations = cells_body(columns = Team)
  ) %>%
  cols_label(
    Team="",
    avg.att_2022="2022",
    avg.att_2023="2023",
    avg.att_2024="2024",
    avg.att_2025="2025",
    Capacity=md("Arena<br>Capacity<br>(2025)"),
    image=""
  ) %>%
  cols_hide(team.cols) %>%
  text_transform(
    locations=cells_body(columns=image),
    fn=function(x) {
      web_image(
        url=x,
        height=35
      )
    }
  ) %>%
  tab_header(
    title=html("WNBA Home Attendance"),
    subtitle="(Excluding 2024 & 2025 Indiana Fever games)"
  ) %>%
  gt_highlight_rows(fill="#F1F1F1") %>%
  tab_style(
    style=cell_text(color=from_column("team.cols")),
    locations=cells_body(columns=everything())
  ) %>%
  
  tab_style(
    style=cell_text(color="black",
                    weight="normal"),
    locations=cells_body(columns=Capacity)
  ) %>%
  tab_options(
    table.background.color = "#F1F1F1",
    column_labels.background.color = "#F1F1F1",
    heading.background.color = "#F1F1F1",
    heading.border.bottom.color = "#F1F1F1",
    table.border.top.color = "#F1F1F1",
    heading.title.font.size=px(24),
    heading.padding=px(5)
  )

gtsave(wnba_att_tab_no_ind_2025,"wnba_att_tab_no_ind_2025.png")


#####################

####  Create Boxplot

#####################

attendance_noind %>%
  filter(Season==2025) %>%
  left_join(wiki.tab.x.noind %>% select(Team,team.name)) %>%
  left_join(med.att.x.noind) %>%
  mutate(team.name=fct_reorder(team.name,1/median),
         Team=fct_reorder(Team,1/median)) %>%
  ggplot(aes(team.name,Attendance))+
  geom_boxplot(aes(color=Team),width=.35,size=.5)+
  ggrepel::geom_text_repel(data=. %>%
                             filter(Season==2025) %>%
                             group_by(Team) %>% slice_max(Attendance,n=1) %>%
                             mutate(Attendance=ifelse(Team %in% c("GS","IND","DAL","CON"),NA,Attendance)),
                           
                           aes(label=Opponent),hjust=-.5,vjust=-.5) +
  geom_point(aes(col=Team),size=2)+
  geom_vline(aes(xintercept=team.name,col=Team),lty=3,alpha=.5)+
  geom_label(aes(y=-3000,label=team.name,col=Team),hjust=0,size=5.5)+
  scale_y_continuous(sec.axis=dup_axis(),expand=c(0,0),limits=c(-3200,22500),
                     breaks=c(5000,10000,15000,20000),labels=c(5000,10000,15000,20000))+
  scale_color_manual(values=c(team.colors.x$colors))+
  scale_fill_manual(values=c(team.colors.x$colors))+
  labs(title="2025 WNBA Home Attendance by Team",
       subtitle="(Excluding Indiana Fever Games)\n"
  )+
  theme_minimal()+
  theme(legend.position="none",
        plot.title=element_text(size=20,hjust=.5),
        plot.subtitle=element_text(size=15,hjust=.5),
        plot.caption=element_text(size=10,hjust=.5),
        axis.title=element_blank(),
        axis.text.y=element_blank(),
        axis.text.x=element_text(size=15),
        plot.background=element_rect(fill="#F0F0F0"),
        panel.grid.major.x=element_line(color="gray80"),
        plot.margin=margin(1,1,1,1,"cm"))+
  coord_flip()

ggsave("2025_home_attendance_no_ind.png",width=10,height=10,units="in")


#####################

####  Create Faceted Boxplots

#####################

attendance_noind %>%
  left_join(wiki.tab.x.noind %>% select(Team,team.name)) %>%
  left_join(med.att.x.noind) %>%
  left_join(team.colors.x.noind %>% select(Team,colors)) %>%
  mutate(team.name=fct_reorder(team.name,1/median)) %>%
  mutate(Team=fct_reorder(Team,1/median)) %>%
  ggplot(aes(Attendance,as.factor(Season),group=Season))+
  geom_boxplot(aes(col=Team),width=.35)+
  geom_point(aes(col=Team))+
  ggrepel::geom_text_repel(data=. %>% 
                             group_by(Team,Season) %>%
                             slice_max(Attendance,n=2),
                           aes(x=Attendance,label=Opponent),hjust=.75,
                           max.overlaps=4)+
  
  scale_color_manual(values=team.colors.x$colors)+
  xlim(0,21000)+
  labs(
    title="WNBA Attendance by Team 2022-2025",
    subtitle="(Excluding 2024 & 2025 Indiana Fever Games"
  )+
  facet_wrap2(.~team.name,nrow=4,labeller=team_labels.x,
              strip = strip_themed(
                background_x = list(element_rect(fill = "#AD96DC"),
                                    element_rect(fill = "#041E42"),
                                    element_rect(fill = "#010101"),
                                    element_rect(fill = "#702F8A"),
                                    element_rect(fill = "#2C5234"),
                                    element_rect(fill = "#CB6015"),
                                    element_rect(fill = "#010101"),
                                    element_rect(fill = "#236192"),
                                    element_rect(fill = "#FC4C02"),
                                    element_rect(fill = "#418FDE"),
                                    element_rect(fill = "#C4D600"),
                                    element_rect(fill = "#C8102E"),
                                    element_rect(fill = "#C8102E")
                                    
                )))+
  theme_bw()+
  theme(legend.position="none",
        strip.text.x = element_text(color="#F1F1F1",size=15),
        plot.title=element_text(size=24,hjust=.5),
        plot.subtitle=element_text(size=16,hjust=.5),
        axis.title=element_blank(),
        axis.text = element_text(size=12,face="bold"),
        plot.background = element_rect(fill = "#F1F1F1"),
        plot.margin=margin(1,1,1,1,"cm"))

ggsave("wnba_attendance_22_25_no_ind.png",width=15,height=15,units="in")


#####################

####  road attendance 2025 - percent capacity

#####################

# create data set

opp.names <- wiki.tab.x %>% select(team.name,Team) %>%
  rename(opp.name=team.name,Opponent=Team) %>%
  mutate(Opponent=ifelse(Opponent=="WSH","WAS",Opponent))

attendance_all_vis <- attendance_all %>%
  filter(Season==2025) %>%
  left_join(opp.names) %>%
  left_join(wiki.tab.x %>% select(team.name,Team,Capacity)) %>%
  mutate(Capacity2=case_when(
    Arena=="T-Mobile Arena" ~ 18000,
    Arena=="EagleBank Arena" ~ 9523,
    Arena=="State Farm Arena" ~ 16888,
    Arena=="United Center" ~ 23500,
    Arena=="TD Garden" ~ 19580,
    Arena=="American Airlines Center" ~ 20000,
    Arena=="CFG Bank Arena" ~ 14000,
    Arena=="Rogers Arena" ~ 19700,
    .default=Capacity
  )) %>%
  mutate(per.cap=round(100*Attendance/Capacity,1),
         per.cap2=round(100*Attendance/Capacity2,1))


median_per_cap.x <- attendance_all_vis %>%
  filter(per.cap <= 100) %>%
  group_by(Opponent) %>%
  summarize(med.pc=median(per.cap),med.pc2=median(per.cap2))

team.colors2.x <- data.frame(
  Opponent = c("ATL","CHI","CON","DAL","GS","IND","LV","LA","MIN","NY","PHX","SEA","WAS"),
  colors = c("#C8102E","#418FDE","#FC4C02","#C4D600","#AD96DC",
             "#041E42","#010101","#702F8A","#236192",
             "#010101","#CB6015","#2C5234","#C8102E")) %>%
  left_join(median_per_cap.x) %>%
  arrange(med.pc)

attendance_all_vis %>%
  filter(per.cap <= 100.2, Team != "GS") %>%
  left_join(median_per_cap.x) %>%
  mutate(opp.names=fct_reorder(opp.name,med.pc)) %>%
  ggplot(aes(opp.names,per.cap))+
  geom_boxplot(aes(color=opp.names),width=.35,size=.5)+
  geom_point(aes(col=opp.names),size=2)+
  geom_vline(aes(xintercept=opp.names,col=opp.names),lty=3,alpha=.5)+
  geom_label(aes(y=-40,label=opp.names,col=opp.names),hjust=0,size=5.5)+
  annotate("label",x=13.2,y=108,
           label="Indiana had 9 games that exceeded\narena capacity: attendance ranged from\n11,183 (@WAS) to 20,409 (@DAL)",
           size=4.5,hjust=0,col="#041E42")+
  annotate("label",x=12,y=108,
           label="Chicago had 3 games that exceeded\narena capacity: attendance ranged from\n9,350 (@WAS) to 17,306 (@LV)",
           size=4.5,hjust=0,col="#418FDE")+
  annotate("label",x=10,y=108,
           label="Minnesota had a game at Las Vegas\nmoved to T-Mobile Arena (Capacity 18,000)\nwhere attendance was 14,656",
           size=4.5,hjust=0,col="#236192")+
  annotate("label",x=8,y=108,
           label="Las Vegas had a game at Washington\nmoved to Eagle Bank Arena (Capacity 9,523)\nwhere the attendance was 9350",
           size=4.5,hjust=0,col="#010101")+
  annotate("label",x=4,y=108,
           label="Seattle @ Atlanta was played in Vancouver\nat Rogers Arena (Capacity 19,700)\nwhere the attendance was 15,892)",
           size=4.5,hjust=0,col="#2C5234")+
  scale_y_continuous(sec.axis=dup_axis(),expand=c(0,0),limits=c(-40,150), #limits=c(-40,205),
                     breaks=seq(0,100,25),labels=scales::percent_format(scale=1))+
  scale_color_manual(values=c(team.colors2.x$colors))+
  scale_fill_manual(values=c(team.colors2.x$colors))+
  labs(title="2025 WNBA Road Attendance by Team",
       subtitle="Percent of Arena Capacity\n (Excluding games moved to larger arenas and GS home games)\n"
  )+
  theme_minimal()+
  theme(legend.position="none",
        plot.title=element_text(size=20,hjust=.5),
        plot.subtitle=element_text(size=15,hjust=.5),
        plot.caption=element_text(size=10,hjust=.5),
        axis.title=element_blank(),
        axis.text.y=element_blank(),
        axis.text.x=element_text(size=15),
        plot.background=element_rect(fill="#F0F0F0"),
        panel.grid.major.x=element_line(color="gray80"),
        plot.margin=margin(1,1,1,1,"cm"))+
  coord_flip(clip="off")

ggsave("2025_road_attendance.png",width=16,height=12,dpi=320)

