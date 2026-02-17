# Load packages
library(DBI)
library(RSQLite)
library(sqldf)

#makes and connects to new database called sleep
con <- dbConnect(RSQLite::SQLite(), "sleep.db")

# reads csv file
df <- read.csv("/Users/isa/feb11/sleepcsv.csv", stringsAsFactors = FALSE)

#renames the columns
colnames(df) <- c("person_id", "gender", "age", "occupation", "sleep_duration",
                  "sleep_quality", "physical_activity", "stress_level",
                  "bmi_cat", "blood_pressure", "heart_rate", "daily_steps",
                  "sleep_disorder")
dbWriteTable(con, "datatable", df, overwrite = TRUE, row.names = FALSE)

#Adding AgeRanges column so i can see different age ranges trends
AgeRanges <- dbGetQuery(con, 
           "SELECT 
              CASE WHEN age <= 30 THEN '25-30'
                WHEN age > 30 AND age <= 35 THEN '31-35'
                WHEN age > 35 AND age <= 40 THEN '36-40'
                WHEN age > 40 AND age <= 45 THEN '41-45'
                WHEN age > 45 AND age <= 50 THEN '46-50'
                WHEN age > 50 AND age <= 55 THEN '51-55'
                WHEN age > 55 AND age <= 60 THEN '56-60'
              END AS AgeRange, *
           FROM datatable
            ")
#Comparing average sleep duration and quality of sleep in different age ranges
Sleep <- sqldf("SELECT AgeRange,
                          ROUND(AVG(sleep_duration), 2) AS 'Average Sleep Duration',
                          ROUND(AVG(sleep_quality), 2) AS 'Average Sleep Quality'
                        FROM AgeRanges
                        GROUP BY AgeRange
                      ")

#separating systolic and diastolic BPs and making them integers so i can
#compare them in my next table
BP <- sqldf("SELECT *, CAST(SUBSTRING(blood_pressure, 1, 3) AS INT) AS sbp,
                 CAST(SUBSTRING(blood_pressure, 5, 2) AS INT) AS dbp
                 FROM AgeRanges
                 ")
#BP Ranges based on AHA BP categories
BP_Ranges <- sqldf("
      SELECT *,
        CASE WHEN sbp < 120 AND dbp < 80 THEN 'Normal'
          WHEN sbp >= 120 AND sbp <= 129 AND dbp < 80 THEN 'Elevated'
          WHEN (sbp >= 130 AND sbp <= 139) OR (dbp >= 80 AND dbp <= 89)
            THEN 'Hypertension Stage 1'
          WHEN sbp >= 140 OR dbp >= 90 THEN 'Hypertension Stage 2'
          WHEN sbp > 180 OR dbp > 120 THEN 'Hypertensive Crisis'
          END AS BP_Category
      FROM BP
                   ")

#now comparing BPs relative to Age Ranges and avg sleep duration and quality
BPandAge <- sqldf("
      SELECT BP_Ranges.AgeRange, blood_pressure AS 'Blood Pressure',
        ROUND(AVG(sbp), 2) AS 'Average Systolic BP',
        ROUND(AVG(dbp), 2) AS 'Average Diastolic BP', 
        BP_Category AS 'BP Category', 
        Sleep.'Average Sleep Duration', Sleep.'Average Sleep Quality'
      FROM BP_Ranges
      JOIN Sleep ON Sleep.AgeRange = BP_Ranges.AgeRange
      GROUP BY BP_Ranges.AgeRange
                  ")

#Stress score using window function row_number to rank stress score
#of each occupation, and showing the top 3 most stressful occupations
StressScore <- sqldf("
      WITH jobstats AS (
        SELECT 
          occupation, 
          COUNT(*) AS frequency,
          ROUND(AVG(stress_level), 2) as avg_stress,
          (AVG(stress_level) * COUNT(*)) AS stress_score
        FROM BP_Ranges
        GROUP BY occupation
      ),
      ranked AS (
        SELECT *,
          ROW_NUMBER() OVER (
            ORDER BY stress_score DESC 
          ) AS stress_rank
        FROM jobstats
      )
      SELECT *
      FROM ranked
      WHERE stress_rank <= 3
                    ")

#To see the relationship between stress and BP
#Was interesting to see that Doctor's have higher "stress score"
#but don't even rank in the top 5 of Mean Arterial Pressure elevated
#Nurse's was the closest in common the MAP and stress scores had 
#to each other and showed the most pattern that can display that 
#stress affects BP
StressAndBP <- sqldf("
    WITH stats AS (
      SELECT 
        occupation,
        COUNT(*) AS frequency,
        ROUND(AVG(stress_level), 2) AS avg_stress,
        (AVG(stress_level) * COUNT(*)) AS stress_score,
        ROUND(AVG(sbp)) AS avg_sbp,
        ROUND(AVG(dbp)) AS avg_dbp,
        ROUND(AVG(dbp) + (AVG(sbp) - AVG(dbp)) / 3.0) AS avg_MAP
      FROM BP_Ranges
      GROUP BY occupation
    ),
    rankedMAP AS(
      SELECT *,
        ROW_NUMBER() OVER (ORDER BY avg_MAP DESC
        ) AS MAP_rank
        FROM stats
    ),
    rankedStress AS (
      SELECT *,
        ROW_NUMBER() OVER (ORDER BY stress_score DESC)
          AS stress_rank
      FROM rankedMAP
    )
    SELECT 
      occupation, 
      avg_MAP AS 'average MAP',
      MAP_rank AS 'MAP rank',
      stress_score AS 'stress score', 
      stress_rank AS 'stress rank'
    FROM rankedStress
    WHERE MAP_rank <= 5 AND stress_rank <= 5
                     ")

#Shows average physical activity and daily steps in age ranges
Activity <- sqldf("
    SELECT 
      AgeRange,
      ROUND(AVG(physical_activity)) AS avg_activitylevel, 
      ROUND(AVG(daily_steps)) AS avg_steps
    FROM AgeRanges
    GROUP BY AgeRange
    ORDER BY avg_activitylevel DESC
    
                  ")

#To see if there are certain age ranges with more occupations than others
OccupationAgeRange <- sqldf("
    SELECT 
      occupation,
      SUM(CASE WHEN AgeRange = '25-30' THEN 1 ELSE 0 END) AS [25-30],
      SUM(CASE WHEN AgeRange = '31-35' THEN 1 ELSE 0 END) AS [31-35],
      SUM(CASE WHEN AgeRange = '36-40' THEN 1 ELSE 0 END) AS [36-40],
      SUM(CASE WHEN AgeRange = '41-45' THEN 1 ELSE 0 END) AS [41-45],
      SUM(CASE WHEN AgeRange = '46-50' THEN 1 ELSE 0 END) AS [46-50],
      SUM(CASE WHEN AgeRange = '51-55' THEN 1 ELSE 0 END) AS [51-55],
      SUM(CASE WHEN AgeRange = '56-60' THEN 1 ELSE 0 END) AS [56-60]
    FROM AgeRanges
    GROUP BY occupation
    ORDER BY occupation
        ")



dbDisconnect(con)
