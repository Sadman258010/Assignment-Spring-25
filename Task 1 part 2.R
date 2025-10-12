# --- COVID-19 Patient Demographic Analysis ---
#Task 1 Part 2

# Loading data and Processing
patients <- read.csv("C:\\Users\\HP\\Desktop\\R\\asignment\\patientsUG.csv", stringsAsFactors = FALSE)
conditions <- read.csv("C:\\Users\\HP\\Desktop\\R\\asignment\\conditionsUG.csv", stringsAsFactors = FALSE)

colnames(patients) <- toupper(colnames(patients))
colnames(conditions) <- toupper(colnames(conditions))


covid_conditions <- subset(conditions, grepl("COVID|CORONA|SARS", DESCRIPTION, ignore.case = TRUE))
covid_patient_ids <- unique(covid_conditions$PATIENT)
covid_patients <- subset(patients, ID %in% covid_patient_ids)

parse_us_date_safe <- function(x) {
  x <- trimws(as.character(x))
  x[x == "" | x == "NULL"] <- NA
  parsed <- rep(NA, length(x))
  formats <- c("%m/%d/%Y", "%m-%d-%Y", "%m/%d/%y", "%m-%d-%y", "%Y-%m-%d")
  for (fmt in formats) {
    suppressWarnings(tmp <- as.Date(x, format = fmt))
    parsed[is.na(parsed) & !is.na(tmp)] <- tmp[is.na(parsed) & !is.na(tmp)]
  }
  parsed
}


covid_patients$BIRTHDATE <- parse_us_date_safe(covid_patients$BIRTHDATE)
covid_patients$DEATHDATE <- parse_us_date_safe(covid_patients$DEATHDATE)

# data pre processing to remove null values
covid_patients <- subset(covid_patients, !is.na(BIRTHDATE))


invalid_death <- !is.na(covid_patients$DEATHDATE) & is.na(parse_us_date_safe(covid_patients$DEATHDATE))
covid_patients <- covid_patients[!invalid_death, ]

# Calculating Age by substracting birth and death date
covid_patients$REFDATE <- ifelse(
  is.na(covid_patients$DEATHDATE),
  as.character(Sys.Date()),
  as.character(covid_patients$DEATHDATE)
)
covid_patients$REFDATE <- as.Date(covid_patients$REFDATE)

covid_patients$AGE <- floor(as.numeric(difftime(covid_patients$REFDATE, covid_patients$BIRTHDATE, units = "days")) / 365.25)
covid_patients <- subset(covid_patients, AGE >= 0 & AGE < 120)

# preparing age groups
covid_patients$AGE_GROUP <- cut(
  covid_patients$AGE,
  breaks = c(-Inf, 18, 35, 50, Inf),
  labels = c("0-18", "19-35", "36-50", "51+")
)


age_distribution <- table(covid_patients$AGE_GROUP)
print(age_distribution)

# Visualizing the data

bar_positions2 <- barplot(
  age_distribution,
  main = "Distribution of COVID-19 Patients by Age Group",
  xlab = "Age Group",
  ylab = "Number of Patients",
  col = "lightgreen",
  border = "white",
  ylim = c(0, max(age_distribution) * 1.25)
)
text(bar_positions2, age_distribution, labels = age_distribution, pos = 3, cex = 0.8, font = 2)