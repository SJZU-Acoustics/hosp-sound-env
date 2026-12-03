# =============================================================================
# 15  Change in sound level for each report with an intervention, with the
#     baseline level and publication year, and the pooled change by
#     intervention category (all categories, including those with fewer than
#     three reports).
# =============================================================================
source("code/helpers.R")
suppressMessages(library(metafor))

sn  <- read_csv(file.path(DATA_CLEAN,"space_noise.csv"),    show_col_types=FALSE)
sm  <- read_csv(file.path(DATA_CLEAN,"study_master.csv"),   show_col_types=FALSE)
nt  <- function(x){x<-str_to_lower(replace_na(as.character(x),""));x<-str_replace_all(x,"[_/]+"," ");str_trim(str_replace_all(x,"[^a-z0-9\\s.<>=]+"," "))}

POST<-"post|after|intervention|treated|non talking|with quiet"; BASE<-"baseline|pre|before|control|background|talking"
simplify_phase<-function(ph,iid){t<-paste(nt(ph),"|",nt(iid));o<-rep("other",length(t));o[str_detect(t,BASE)]<-"baseline";o[str_detect(t,POST)]<-"post";o}

df<-sn%>%mutate(laeq=suppressWarnings(as.numeric(laeq_db_mid)))%>%
  filter(contrast_flag(.)=="exact",is.finite(laeq),laeq>=20,laeq<=130)%>%
  mutate(phase=simplify_phase(intervention_phase,intervention_id))%>%filter(phase%in%c("baseline","post"))
fam<-intervention_families()
drop_ids<-fam$study_id[fam$family=="not_intervention"]
df<-df%>%filter(!study_id%in%drop_ids)
tmap<-df%>%distinct(study_id)%>%arrange(study_id)%>%
  left_join(fam%>%rename(type=family),by="study_id")%>%mutate(type=replace_na(type,"unspecified"))
coarse<-df%>%group_by(study_id,phase)%>%summarise(cnt=n(),m=mean(laeq),s=sd(laeq),.groups="drop")%>%
  pivot_wider(names_from=phase,values_from=c(cnt,m,s))%>%
  filter(cnt_baseline>1,cnt_post>1,s_baseline>0,s_post>0)%>%
  mutate(yi=m_post-m_baseline,vi=pmax(s_baseline^2/cnt_baseline+s_post^2/cnt_post,1e-8),baseline_level=m_baseline)%>%
  left_join(tmap,by="study_id")%>%left_join(sm%>%select(study_id,year_num,country,study_design),by="study_id")

type_rank<-coarse%>%group_by(type)%>%group_modify(~{p<-dl_pool(.x$yi,.x$vi);if(is.null(p))tibble()else p})%>%
  ungroup()%>%select(type,k,pooled,ci_low,ci_high)%>%arrange(pooled)
write_out(type_rank,"15A_intervention_type_ranking")
write_out(coarse%>%select(study_id,type,yi,vi,baseline_level,year_num),"15A_intervention_effects_full")
