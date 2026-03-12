source("src/00_misc.R")

# define path for PDMS data set
clindat_folder <- "data/raw/pdms_data/PDMS_2022_06_16"

# define path for REDCap dataset
redcap_path <- "data/raw/redcap_data/SepsisDataNet_DATA_2024-07-17_1446.csv"

# # this list contains only ids of patient which recieved at vancomycin as iv and
# # perfusor iv at least once and has at least one measurement for vancomycin
pt_id_list <- c("KKB-106", "KKB-114", "KKB-12", "KKB-13", "KKB-132", "KKB-145",
                "KKB-147", "KKB-157", "KKB-177", "KKB-178", "KKB-18", "KKB-183",
                "KKB-184", "KKB-189", "KKB-19", "KKB-197", "KKB-198", "KKB-202",
                "KKB-21", "KKB-229", "KKB-233", "KKB-235", "KKB-236", "KKB-237",
                "KKB-238", "KKB-24", "KKB-240", "KKB-244", "KKB-246", "KKB-248",
                "KKB-253", "KKB-254", "KKB-261", "KKB-264", "KKB-27", "KKB-282",
                "KKB-284", "KKB-285", "KKB-286", "KKB-290", "KKB-295", "KKB-304",
                "KKB-305", "KKB-307", "KKB-309", "KKB-312", "KKB-315", "KKB-319",
                "KKB-320", "KKB-35", "KKB-36", "KKB-37", "KKB-43", "KKB-45",
                "KKB-50", "KKB-54", "KKB-60", "KKB-67", "KKB-73", "KKB-77",
                "KKB-79", "KKB-81", "KKB-91", "KKB-97", "KKB-99")

# read REDCap data to fill in gaps in the PDMS dataset
redcap_dat <- read_csv(redcap_path)

# only select relevant variables
redcap_dat <- redcap_dat %>%
  select(
    "record_id",
    "sex",
    "height_cm",
    "weight_kg",
    "bmi",
    contains("sapslldrg"),
    contains("comorb_")
  )

colnames(redcap_dat) <- toupper(colnames(redcap_dat))

# harmonize the column name for the patient ID
colnames(redcap_dat)[1] <- "PT_ID"

# only choose regular KKB patients
redcap_dat <- redcap_dat %>% 
  filter(str_detect(PT_ID, "KKB-"), !str_detect(PT_ID, "cKKB-"))

myvroom <- function(ptid,
                    domain,
                    dec_mark = ".",
                    ...) {
  
  ## define correct name for a patient specific folder of raw data
  pt_folder <-
    list.files(clindat_folder,
               pattern = paste0("_", ptid, "_"),
               full.names = TRUE)
  
  ## extract path for choosen domain
  domain_file <- list.files(pt_folder, pattern = domain, full.names = TRUE)
  
  ## maybe already select only necessary columns to reduce needed workspace
  vroom(domain_file, 
        delim = ";",
        show_col_types = FALSE,
        locale = locale(encoding = "latin1", decimal_mark = dec_mark),
        ...)
}


pt_t <- myvroom(ptid = "KKB-13",
                domain = "TREATMENTS", 
                col_types = "fff??",
                col_select = c("TREATMENTID", "TREATMENTNAME", "SUBSTANCEUNIT"))


pt_tgm <- myvroom(ptid = "KKB-13", domain = "TREATMENTGROUPMAP", col_types = "ff")

## TREATMENTGROUPS.csv contains for every treatment in column GROUPNAME an 
## unique identifying index column CATEGORYINDEX, which matches the explicit
## name of the treatment category in the column CATEGORYNAME in 
## ORDERSCATEGORIES.csv and enables to distinguish for example between
## clinical diagnostic measures and actual drug treatment
pt_tg <- myvroom(ptid = "KKB-13",
                 domain = "TREATMENTGROUPS",
                 col_types = "ffff",
                 col_select = c("GROUPID", "GROUPNAME", "CATEGORYINDEX"))

## ORDERCATEGORIES.csv contains 
pt_oc <- myvroom(ptid = "KKB-13",
                 domain = "ORDERSCATEGORIES",
                 col_types = "ff")

# combine complete information about treatments
t_info <- pt_t %>% 
  left_join(pt_tgm) %>% 
  left_join(pt_tg) %>% 
  left_join(pt_oc)

pt_gen <- myvroom(ptid = "KKB-13",
                  domain = "GENDERS", 
                  col_types = "ff")

## ORDERDETAILTYPE.csv contains the labels of details especially about the
## medication treatments
pt_odt <- myvroom(
  ptid = "KKB-13",
  domain = "ORDERDETAILTYPE",
  col_types = "fff",
  col_select = c("ID", "NAMEIDENT")
)

## join_single_pt() joins multiple raw files for one single patient in an
## ordered manner
read_pt_raw <- function(ptid = "KKB-106") {
  
  ## DEMOGRAPHICS.csv contains information about the 
  pt_dem <- myvroom(ptid = ptid,
                    domain = "DEMOGRAPHICS",
                    col_types = "fffTfdd",
                    col_select = c("CASEID", "BIRTHDATE", "GENDER"))
  
  ## STAYS.csv contains
  pt_icu <- myvroom(ptid = ptid,
                    domain = "STAYS", 
                    col_types = "fTfTffd",
                    col_select = c("CASEID", "ADMISSIONDATE", "ADMISSIONSOURCE", "DISCHARGEDATE", "TARGETWARD", "STAYLENGTH"),
                    dec_mark = ","
                    )
  
  pt_info <- pt_dem %>% 
    mutate(PT_ID = ptid) %>%
    left_join(pt_icu) 
  # %>% left_join(pt_gen, by = c("GENDER" = "ID"))
  
  if(nrow(redcap_dat[redcap_dat$PT_ID == ptid,]) == 1){
    pt_info <- pt_info %>% left_join(redcap_dat)
  }
  
  pt_o <- myvroom(ptid = ptid,
                  domain = "ORDERS[.]",
                  col_types = "ffffffTddffd",
                  col_select = c("CASEID", "ORDERID", "GROUPID", "TREATMENTID", "TREATMENTNAME", "CONFIRMEDUNTIL", "NUMADMINS"))
  
  
  pt_o2 <- left_join(pt_o, t_info) %>% select(-c(GROUPID, CATEGORYINDEX))
  
  ## ORDERSPECADMINS.csv contains every ordered treatment or measured clinical
  ## "parameter" like vital parameters or lab values
  pt_osa <- myvroom(ptid = ptid,
                    domain = "ORDERSPECADMINS",
                    col_types = "ffffTcd",
                    dec_mark = ",")
  pt_osa[,"ADMINID"] <- NULL
  
  ## ORDERSPECS.csv contains the beginning and the end of the specific treatment
  ## and also the duration of
  pt_os <- myvroom(ptid = ptid,
                   domain = "ORDERSPECS",
                   col_types = "fffTcT") %>%
    mutate(DURATION = as.numeric(str_replace(DURATION, ",", ".")))
  
  ## ORDERSPECDETAILS.csv contains
  pt_osd <- myvroom(ptid,
                    domain = "ORDERSPECDETAILS",
                    col_types = "fffffcd",
                    dec_mark = ",")
  pt_osd[, c("TEXTVALUE", "BOXID")] <- NULL
  
  pt_s <- left_join(pt_osd, pt_odt, by=c("CONTENTTYPE" = "ID"))
  pt_s["CONTENTTYPE"] <- NULL
  pt_s <- pt_s %>% 
    filter(NAMEIDENT %in% c("Volume", "VolumeRate", "Dose", "SubstRate"))
  pt_s <- pt_s %>% pivot_wider(names_from = NAMEIDENT, values_from = NUMVALUE)
  
  ## ASSESSMENTSCORES.csv contains information about the clinical scores including
  ## all subscores as a clinical measurement instrument
  pt_ass <- myvroom(
    ptid = ptid,
    domain = "ASSESSMENTS[.]",
    col_types = "ffffdTc",
    col_select = c("CASEID", "NOTION", "ITEMID", "REPORTDATE")
  )
  colnames(pt_ass)[2:4] <- c("TREATMENTNAME", "NUMVALUE", "ADMINDATE")
  pt_ass$PT_ID <- ptid
  pt_ass$BEGIN <- pt_ass$ADMINDATE
  pt_ass$END <- pt_ass$ADMINDATE
  pt_ass$CATEGORYNAME <- "Scores"
  
  pt_sofa <- pt_ass %>% filter(str_detect(TREATMENTNAME, "SOFA")) %>% 
    group_by(CASEID, ADMINDATE, PT_ID, BEGIN, END, CATEGORYNAME) %>%
    reframe(NUMVALUE = sum(NUMVALUE)) %>%
    mutate(TREATMENTNAME = "SOFA")
  
  pt_ass <- bind_rows(pt_ass, pt_sofa)
  
  res <- pt_osa %>%
    left_join(pt_os)  %>%
    left_join(pt_o2)  %>%
    left_join(pt_info) %>%
    bind_rows(pt_ass) %>%
    left_join(pt_s)
    
  res <- res %>%
    mutate(AGE = floor(decimal_date(ADMISSIONDATE) - decimal_date(BIRTHDATE)))
  
  res <- res %>% 
    mutate(NUMVALUE = ifelse(TREATMENTNAME == "Vancomycin-Spiegel" & TEXTVALUE == "<0.24", 0, NUMVALUE))
  
  return(res)
}
