# =============================================================================
# 02_dw_lookup.R - GBD health state + disability weight for every condition
# =============================================================================
# inputs/condition_dw_lookup.csv holds, per intervention, the GBD health state
# that best represents the main disabling consequence of its condition, and a
# duration (years) applied in YLD = cases x DW x duration (default 1 = the
# prevalence-based convention used in the project's disease scripts).
# The file is created from the rules below on first run and never overwritten;
# edit health_state / duration_years there and re-run. DW values are always
# re-read from the CEMA warehouse GBD table (latest of rounds 2023/2021/2019).
# =============================================================================

# Ordered rules: first match wins. `on` = text searched: "head" = condition text
# before the first "(" or ";" (main condition), "all" = condition + intervention.
DW_RULES <- tribble(
  ~on,   ~pattern,                                                                 ~health_state,
  "all", "not an intervention",                                                     NA,
  "head","soft-tissue defects",                                                    "Disfigurement, level 1",
  "head","suspected|uncertain nature|of uncertain",                                "Generic uncomplicated disease: anxiety about diagnosis",
  "head","(?<!pre)malignan|cancer|carcinoma|sarcoma|lymphoma|mesothelioma",         "Cancer, diagnosis and primary therapy",
  "all", "wilms|neuroblastoma|ossn|ocular surface squamous",                         "Cancer, diagnosis and primary therapy",
  "head","living kidney donation",                                                  "Asymptomatic",
  "all", "end-stage kidney|eskd|haemodialysis|dialysis",                            "End-stage renal disease, on dialysis",
  "head","colostomy in situ|stoma",                                                 "Stoma",
  "all", "vesicovaginal",                                                           "Vesicovaginal fistula",
  "all", "rectovaginal",                                                            "Rectovaginal fistula",
  "head","stress urinary incontinence",                                             "Stress incontinence",
  "head","exstrophy|bladder neck|neurogenic bladder|vesico-colic",                  "Urinary incontinence",
  "head","neck of femur|intertrochanteric|hip arthritis|avascular",                 "Fracture of neck of femur (short term, with or without treatment)",
  "head","fracture of femur|femoral fracture|slipped upper femoral|skeletal traction","Fracture of femur, other than femoral neck (short term, with or without treatment)",
  "head","patella|tibia|fibula|open fracture|unstable or open|external fixation|intra-articular", "Fracture of patella, tibia or fibula or ankle (short term, with or without treatment)",
  "head","radius|ulna|forearm|radial head",                                         "Fracture of radius or ulna (short term, with or without treatment)",
  "head","clavicle|humerus",                                                        "Fracture of clavicle, scapula or humerus (short or long term, with or without treatment)",
  "head","pelvis|acetabul",                                                         "Fracture of pelvis (short term, with or without treatment)",
  "head","depressed skull|skull bone defect|fractures of upper face",               "Fracture of skull (short or long term, with or without treatment)",
  "head","fracture of mandible|fracture of zygoma|orbital fracture|fractured nose|midface|pan-facial|dentoalveolar|mandible/maxilla", "Fracture of face bone (short or long term, with or without treatment)",
  "head","unsalvageable (lower|foot)|diabetic/pad gangrene|amputat.*(leg|knee)",    "Amputation of one lower limb (long term, with treatment)",
  "head","unsalvageable (upper|forearm)",                                           "Amputation of one upper limb (long-term, with treatment)",
  "head","digits",                                                                  "Amputation of finger(s), excluding thumb (long term, with or without treatment)",
  "head","diabetic foot",                                                           "Diabetic neuropathy with diabetic foot",
  "head","burns and skin loss >10%",                                                "BURN_LARGE",
  "head","burns and skin loss <10%|burn",                                           "Burns, <20% total burned surface area without lower airway burns (short term, with or without treatment)",
  "head","dislocation|shoulder instab",                                             "Dislocation of shoulder (with or without treatment)",
  "head","cruciate|meniscus|ligament|intra-articular joint",                        "Dislocation of knee (with or without treatment)",
  "head","thoracic outlet|cervical rib|rotator cuff|impingement|carpal tunnel|nerve entrapment|dupuytren|fascial contracture", "Musculoskeletal problems, upper limbs, moderate",
  "head","tendon",                                                                  "Musculoskeletal problems, lower limbs, moderate",
  "head","replacement|knee osteoarthritis|destroyed|joint pathology|septic arthritis|synovitis|bone deformity|non-union|limb-length|club foot|talipes|foot deformity|osteomyelitis|bone lesion", "Musculoskeletal problems, lower limbs, moderate",
  "head","spinal cord|myelopathy|spinal tumour",                                    "Spinal cord lesion below neck level (treated)",
  "head","spinal|disc prolapse|spinal canal|scoliosis|spondyl",                     "Back pain, severe, with leg pain",
  "head","cervical spondylosis",                                                    "Neck pain, severe",
  # eye
  "head","cataract",                                                                "Distance vision, moderate impairment",
  "head","absolute glaucoma|refractory|blind painful|corneal blindness|corneal opacity", "Distance vision blindness",
  "head","glaucoma|bleb|retinal detachment|macular|vitreo|retinopathy|neovascular eye|endophthalmitis|intraocular foreign|open globe|hyphaema", "Distance vision, severe impairment",
  "head","anophthalmic|strabismus|orbital implant|contracted anophthalmic",         "Distance vision, monocular",
  "head","keratoconus|corneal|ocular surface|intraocular lens|dropped lens|silicone oil|scleral buckle|iris|trichiasis|entropion", "Distance vision, moderate impairment",
  "head","ptosis|blepharoptosis|dermatochalasis|ectropion|eyelid|epiblepharon|lacrimal|nasolacrimal|dacryocyst|punctal|canthal|pterygium|conjunctival|lagophthalmos|corneal exposure|orbital", "Disfigurement, level 1",
  # ear, nose, throat
  "head","severe-to-profound|sensorineural",                                        "Hearing loss, profound",
  "head","tympanic|chronic otitis|cholesteatoma|mastoid",                           "Hearing loss, moderate",
  "head","otitis media with effusion|glue ear",                                     "Hearing loss, mild",
  "head","tonsil|adenoid|sleep apnoea|snoring",                                     "Infectious disease, acute episode, moderate",
  "head","rhinosinusitis|sinusitis|nasal polyp|turbinate|septum|epistaxis",         "Infectious disease, acute episode, mild",
  "head","laryngotracheal|subglottic|tracheal|airway obstruction|laryngeal lesion|benign/premalignant laryngeal", "COPD and other chronic respiratory problems, moderate",
  "head","foreign bod",                                                            "Infectious disease, acute episode, moderate",
  # cardiovascular
  "all", "congenital heart|atrial septal|ventricular septal|patent ductus|coarctation|transposition|pulmonary valve stenosis|cyanotic", "Congenital heart disease",
  "head","ischaemic heart|coronary",                                                "Angina pectoris, moderate",
  "head","bradycardia|heart block|sick sinus|syncope|sudden cardiac|ventricular tachy|pacemaker", "Cardiac conduction disorders and cardiac dysrhythmias",
  "head","valve|mitral|aortic valve|rheumatic|heart failure|cardiomyopathy|myocarditis|pericardi|tamponade|structural heart|haemodynamic|pulmonary hypertension", "Heart failure, moderate",
  "head","cardiogenic shock",                                                       "Heart failure, severe",
  "head","cerebrovascular|carotid|intracranial aneurysm|cerebral arteriovenous|intracerebral|subarachnoid", "Stroke, long-term consequences, moderate",
  "head","aneurysm|dissection",                                                     "Generic uncomplicated disease: worry and daily medication",
  "head","peripheral arterial|arterial occlusive|arterial stenosis|limb ischaemia|arterial embolism|renal artery stenosis|arterial disease", "Claudication",
  "head","varicose|venous ulcer|venous insufficiency",                              "Disfigurement, level 1 with itch/pain",
  "head","venous thromboembolism|thrombosis",                                       "Generic uncomplicated disease: worry and daily medication",
  "head","arterial injury|traumatic arterial",                                      "Crush injury (short or long term, with or without treatment)",
  "head","arteriovenous malformation|haemangioma|lymphatic malformation",           "Disfigurement, level 2",
  "head","hyperhidrosis|raynaud",                                                   "Disfigurement, level 1",
  # neuro
  "head","hydrocephalus|spina bifida|encephalocele",                                "Motor plus cognitive impairments, moderate",
  "head","subdural|extradural|epidural|intracerebral haemorrhage|raised intracranial|head injury|brain abscess", "Motor plus cognitive impairments, mild",
  "head","intracranial|brain|posterior fossa|nerve tumour",                         "Cancer, diagnosis and primary therapy",
  "head","facial nerve palsy|facial nerve",                                         "Disfigurement, level 2",
  "head","nerve injury|nerve",                                                      "Motor impairment, mild",
  # digestive / abdominal
  "head","oesophageal varices|portal hypertension|bleeding oesophageal",            "Decompensated cirrhosis of the liver",
  "head","perforat|strangulat|rupture|burst abdomen|dehiscence|abdominal trauma|splenic injury|bladder injury|renal trauma|urological acute|ectopic pregnancy", "Abdominopelvic problem, severe",
  "head","salivary",                                                                "Infectious disease, acute episode, mild",
  "head","benign prostatic|bph|prostatic hyperplasia",                              "Benign prostatic hypertrophy, symptomatic cases",
  "head","bladder outlet|urethral|meatal",                                          "Abdominopelvic problem, mild",
  "head","urolithiasis|calculus|calculi|stone|ureteric|hydronephrosis|pelviureteric|obstructed kidney|obstructive uropathy|upper urinary tract|vesicoureteric", "Abdominopelvic problem, moderate",
  "head","gallstone|cholecyst|biliary|jaundice|gastric outlet",                     "Abdominopelvic problem, moderate",
  "head","appendicitis|peritonitis|acute abdomen|acute surgical abdomen|intussusception|volvulus|obstruction|malrotation|gangrene|intestinal", "Abdominopelvic problem, severe",
  "head","gallstone|cholecyst|biliary|jaundice|liver|hydatid|ascites|pancrea|periampullary", "Abdominopelvic problem, moderate",
  "head","peptic|duodenal ulcer|gastric outlet|gastro-oesophageal reflux|hiatus|achalasia|dysphagia|pharyngeal pouch|inability to swallow", "Abdominopelvic problem, moderate",
  "head","hirschsprung|anorectal malformation|biliary atresia|omphalocele|gastroschisis|pyloric stenosis|diaphragmatic hernia|caecal", "Abdominopelvic problem, moderate",
  "head","hernia|haemorrhoid|anal fissure|anal fistula|perianal|pilonidal|anorectal|abdominal wall", "Abdominopelvic problem, mild",
  # urology
  "head","benign prostatic|bph|prostatic hyperplasia",                              "Benign prostatic hypertrophy, symptomatic cases",
  "head","urolithiasis|calculus|calculi|stone|ureteric|hydronephrosis|pelviureteric|obstructed kidney|obstructive uropathy|non-functioning kidney|upper urinary tract|kidney", "Abdominopelvic problem, moderate",
  "head","urethral|meatal|bladder outlet|ureteral|urethra",                         "Abdominopelvic problem, mild",
  "head","hypospadias|epispadias|sex development|penile",                           "Disfigurement, level 1",
  "head","undescended|cryptorchid",                                                 "Generic uncomplicated disease: anxiety about diagnosis",
  "head","testicular disease|torsion",                                              "Epididymo-orchitis",
  "head","hydrocele|varicocele|phimosis",                                           "Abdominopelvic problem, mild",
  # gynaecology / obstetric
  "head","ectopic",                                                                 "Abdominopelvic problem, moderate",
  "head","pelvic abscess|uterine rupture|obstetric haemorrhage",                    "Abdominopelvic problem, severe",
  "head","infertility|tubal",                                                       "Infertility, primary",
  "head","intrauterine adhesions|uterine anomal",                                   "Infertility, secondary",
  "head","fibroid|uterine|menstrual|endometrial|endometriosis|ovarian|adnexal|adhesion|pelvic", "Abdominopelvic problem, moderate",
  "head","prolapse|bartholin|cervical incompetence|intrauterine contraceptive|iucd", "Abdominopelvic problem, mild",
  "head","vulvar",                                                                  "Disfigurement, level 1 with itch/pain",
  # breast, thyroid, endocrine
  "head","gynaecomastia|breast hypertrophy|macromastia",                            "Disfigurement, level 1",
  "head","thyroid",                                                                 "Hyperthyroidism",
  "head","adrenal",                                                                 "Generic uncomplicated disease: worry and daily medication",
  # chest
  "head","empyema|pleural|pneumothorax|haemothorax|bronchiectasis|lung|mediastinal|bronchopleural|tracheo-oesophageal", "COPD and other chronic respiratory problems, moderate",
  # head & neck / plastics / skin
  "head","cleft palate|velopharyngeal|oronasal fistula|palatal",                    "Speech problems",
  "head","cleft",                                                                   "Disfigurement, level 1",
  "head","temporomandibular|trismus|dentofacial|craniofacial|facial contour|jaw|mandib|maxill|alveolar|odontogenic|oro-antral|oral mucosal", "Disfigurement, level 2",
  "head","contracture|scar|soft-tissue defects|skin/scar|wounds|scalp|facial soft|facial lacerat|lip|nasal deformity|syndactyly|torticollis|sternomastoid", "Disfigurement, level 1",
  "head","salivary|submandibular|parotid",                                          "Infectious disease, acute episode, mild",
  "head","lipoma|lump|cyst|mass|lesion|tumour|thyroglossal|branchial",              "Generic uncomplicated disease: anxiety about diagnosis",
  "head","plates|hardware|implant|stent|in situ|retained|battery|expander|intravascular foreign", "Generic uncomplicated disease: anxiety about diagnosis",
  "head","csf leak|dural",                                                          "Generic uncomplicated disease: worry and daily medication",
  "head","infection|abscess|cellulitis|necrotising",                                "Infectious disease, acute episode, severe"
)
DW_FALLBACK <- "Generic uncomplicated disease: anxiety about diagnosis"

assign_health_state <- function(condition, intervention) {
  head_txt <- str_to_lower(str_split_i(condition, "\\(|;", 1))
  all_txt  <- str_to_lower(paste(condition, intervention))
  map2_chr(head_txt, all_txt, function(h, a) {
    for (i in seq_len(nrow(DW_RULES))) {
      txt <- if (DW_RULES$on[i] == "head") h else a
      if (str_detect(txt, DW_RULES$pattern[i])) return(DW_RULES$health_state[i] %||% NA_character_)
    }
    paste0("FALLBACK::", DW_FALLBACK)
  })
}

build_dw_lookup <- function(inp) {
  f <- file.path(CFG$input_dir, paste0("condition_dw_lookup", CFG$tag, ".csv"))
  dwt <- inp$dw_table
  # the large-burn state name contains a non-ASCII ">=" in the source file
  burn_large <- dwt$health_state[str_detect(dwt$health_state, "^Burns, .20% total burned surface area \\(short term")][1]
  if (!file.exists(f)) {
    lk <- inp$map |>
      filter(is_intervention) |>
      mutate(hs = assign_health_state(condition, intervention),
             dw_rule = if_else(str_starts(hs, "FALLBACK::"), "fallback (no rule matched) - review", "rule"),
             health_state = str_remove(hs, "^FALLBACK::"),
             health_state = if_else(health_state == "BURN_LARGE", burn_large, health_state),
             duration_years = 1) |>
      dplyr::select(no, intervention, specialty, condition, icd, health_state, duration_years, dw_rule)
    write_excel_csv(lk, f)
    cat("  created", f, "- review and edit as needed\n")
  }
  lk <- read_csv(f, show_col_types = FALSE)
  if (!"rr" %in% names(lk)) {               # relative risk for PAF (Levin); editable
    lk <- lk |> mutate(rr = CFG$paf_rr_default, rr_source = "default 2.0 (project scripts, GBD 2019)")
    write_excel_csv(lk, f)
  }
  lk <- lk |>
    dplyr::select(no, intervention, health_state, duration_years, dw_rule, rr, rr_source) |>
    mutate(health_state = str_squish(health_state)) |>
    left_join(dwt, by = "health_state")
  bad <- lk |> filter(is.na(dw_mean))
  if (nrow(bad)) {
    print(bad |> dplyr::select(no, intervention, health_state))
    stop("Health states above are not in the GBD DW table - fix condition_dw_lookup.csv")
  }
  cat("  DW assigned:", nrow(lk), "| fallback rows to review:", sum(str_detect(lk$dw_rule, "fallback")), "\n")
  lk
}
