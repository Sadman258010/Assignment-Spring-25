# TASK 1 : Section 1

# Data Loading and processing
patients <- read.csv("C:\\Users\\HP\\Desktop\\R\\asignment\\patientsUG.csv", stringsAsFactors = FALSE)
conditions <- read.csv("C:\\Users\\HP\\Desktop\\R\\asignment\\conditionsUG.csv", stringsAsFactors = FALSE)

covid_conditions <- subset(conditions, grepl("COVID", conditions$DESCRIPTION, ignore.case = TRUE))


covid_patient_ids <- unique(covid_conditions$PATIENT)


covid_patients <- subset(patients, Id %in% covid_patient_ids)

county_distribution <- table(covid_patients$COUNTY)


#visualizing the result with bar chart

print(county_distribution)

names(county_distribution) <- gsub(" County", "", names(county_distribution))

bar_positions <- barplot(county_distribution,
                         main = "Distribution of COVID-19 Patients by County",
                         xlab = "County",
                         ylab = "Number of COVID-19 Patients",
                         col = "skyblue",
                         border = "white",
                         las = 2,  
                         cex.names = 0.6,  
                         cex.axis = 0.9,
                         cex.lab = 1,
                         cex.main = 1.3,
                         ylim = c(0, max(county_distribution) * 1.25),
                         space = 0.5)


text(x = bar_positions,
     y = county_distribution,
     labels = county_distribution,
     pos = 3,
     cex = 0.8,
     col = "black",
     font = 2)