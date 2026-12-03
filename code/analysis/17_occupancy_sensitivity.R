# =============================================================================
# 17  Pooled LAeq of operating rooms and patient rooms with all observations,
#     without unoccupied rooms, and with occupied rooms only.
# =============================================================================
source("code/helpers.R")
suppressMessages(library(metafor))

sn <- read_csv(file.path(DATA_CLEAN,"space_noise.csv"), show_col_types=FALSE)
nc <- function(x){x<-str_to_lower(str_trim(as.character(x)));ifelse(is.na(x)|x=="","unknown",x)}

base <- sn %>% mutate(laeq=suppressWarnings(as.numeric(laeq_db_mid)),
                      sd=suppressWarnings(as.numeric(laeq_sd_db_mid)),
                      nm=suppressWarnings(as.numeric(n_measurements_num)),
                      unit=nc(unit_type_norm), occ=nc(s_occupancy)) %>%
  filter(laeq_db_flag=="exact",is.finite(laeq),laeq>=20,laeq<=130) %>%
  mutate(row_vi=ifelse(is.finite(sd)&sd>0&is.finite(nm)&nm>1, sd^2/nm, NA_real_),
         is_unocc = str_detect(occ,"unocc|empty|vacant|not occ|without|simulat"),
         is_occ   = str_detect(occ,"occup") & !is_unocc)

# report-level inverse-variance mean, then DerSimonian-Laird pool, for one unit
pool_unit <- function(df, u, min_k=3){
  d <- df %>% filter(unit==u)
  su <- d %>% group_by(study_id) %>%
    summarise(laeq_study=if(any(!is.na(row_vi))){w<-1/row_vi[!is.na(row_vi)];sum(w*laeq[!is.na(row_vi)])/sum(w)}else mean(laeq),
              vi_study=if(any(!is.na(row_vi))) 1/sum(1/row_vi[!is.na(row_vi)]) else NA_real_, .groups="drop")
  iv <- su %>% filter(is.finite(vi_study),vi_study>0)
  if(nrow(iv)<min_k) return(tibble(pooled=NA,ci_low=NA,ci_high=NA,k=nrow(iv)))
  p <- dl_pool(iv$laeq_study, iv$vi_study)
  tibble(pooled=round(p$pooled,4), ci_low=round(p$ci_low,4), ci_high=round(p$ci_high,4), k=p$k)
}

occ_sets <- list(all=base, exclude_unoccupied=base%>%filter(!is_unocc), occupied_only=base%>%filter(is_occ))
A <- map_dfr(names(occ_sets), function(nm) map_dfr(c("operating_room","patient_room"), function(u){
  r<-pool_unit(occ_sets[[nm]],u); mutate(r, condition=nm, unit=u)})) %>%
  select(unit,condition,k,pooled,ci_low,ci_high)
write_out(A,"17A_occupancy_sensitivity")
