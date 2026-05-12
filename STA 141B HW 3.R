#HW 3 

install.packages("DBI")
install.packages("RSQLite")
install.packages("dplyr")
install.packages("ggplot2")

library(DBI)
library(RSQLite)

con <- dbConnect(RSQLite::SQLite(), "C:\\Users\\mothe\\Downloads\\stats.stackexchange.db")
dbListTables(con)
dbListFields(con, "Posts")
dbListFields(con, "Users")
dbListFields(con, "Badges")
dbListFields(con, "Comments")


#Question 1: What is the date range for the questions and answers in this database?
#Take a look at Comments, has a CreationDate which will have a date. 
#Take a look at PostHistory as well, contains a post history and probably will have a date in there 
dbGetQuery(con, " 
           SELECT* 
           FROM Posts
           Limit 10
")
dbGetQuery(con, "
           SELECT*
           FROM Comments
           Limit 2
")
dbGetQuery(con, "
           SELECT DISTINCT PostTypeId
           FROM Posts
          
")

dbGetQuery(con, "
           SELECT *
           FROM PostTypeIdMap
")
dbGetQuery(con, "
    SELECT id, value
    FROM PostTypeIdMap
")

#Answer 
dbGetQuery(con, "
           SELECT
            MIN(CreationDate) AS earliest_date,
            MAX(CreationDate) AS latest_date
           FROM Posts
           WHERE PostTypeId IN (1,2)
")


#Question 2 How many Users are there, how many users joined since 2020, how many users joined each year. Use a plot to describe this.

dbGetQuery(con,"
           SELECT*
           FROM Users
           Limit 4
")

dbGetQuery(con, "
           SELECT COUNT(*)
           FROM Users
")
dbGetQuery(con, "
           SELECT CreationDate >= 2020
           ")


dbGetQuery(con, "SELECT COUNT(*)
           FROM Users
           WHERE CreationDate > 2020
")

dbGetQuery(con, "SELECT strftime('%Y', CreationDate) AS year, COUNT(*)
           FROM Users
           GROUP BY year")

df <- dbGetQuery(con, "
    SELECT 
        strftime('%Y', CreationDate) AS year,
        COUNT(*) AS num_users
    FROM Users
    GROUP BY year
    ORDER BY year
")

names(df)
df$year <- as.numeric(df$year)
library(ggplot2)

ggplot(df, aes(x = year, y = num_users)) +
  geom_line() +
  geom_point() +
  labs(
    title = "Users Joined per Year",
    x = "Year",
    y = "Number of Users"
  )

barplot(df$num_users,
        names.arg = df$year,
        main = "Users Joined per Year",
        xlab = "Year",
        ylab = "Number of Users",
        col = "blue",
        las = 2)   # rotates labels so they fit

dbListFields(con, "Posts")
dbGetQuery(con, "SELECT COUNT(DISTINCT OwnerUserId)
           FROM Posts
           WHERE PostTypeId =1
           
           
")


dbGetQuery(con,"
           SELECT COUNT(DISTINCT OwnerUserId) AS num_only_answered
           FROM Posts
           WHERE PostTypeId = 2 
            AND OwnerUserId IS NOT NULL
            AND OwnerUserId NOT IN (
                SELECT DISTINCT OwnerUserId
                FROM Posts
                WHERE PostTypeId = 1
                  AND OwnerUserId IS NOT NULL
           )
") 

dbGetQuery(con, "
+    SELECT COUNT(DISTINCT UserId) AS num_only_commented
+    FROM Comments
+    WHERE UserId IS NOT NULL
+      AND UserId NOT IN (
+          SELECT DISTINCT OwnerUserId
+          FROM Posts
+          WHERE PostTypeId IN (1, 2)
+            AND OwnerUserId IS NOT NULL
+      )
")


dbGetQuery(con, "
    SELECT COUNT(*) AS num_no_posts_or_comments
    FROM Users
    WHERE Id NOT IN (
        SELECT OwnerUserId 
        FROM Posts 
        WHERE OwnerUserId IS NOT NULL
    )
    AND Id NOT IN (
        SELECT UserId 
        FROM Comments 
        WHERE UserId IS NOT NULL
    )
")

dbGetQuery(con, "
    SELECT DISTINCT PostTypeId
    FROM Posts
")


dbGetQuery(con, "
    SELECT 
        q.Id AS question_id,
        q.CreationDate AS question_date,
        MIN(a.CreationDate) AS first_answer_date
    FROM Posts AS q
    JOIN Posts AS a
        ON q.Id = a.ParentId
    WHERE q.PostTypeId = 1
      AND a.PostTypeId = 2
    GROUP BY q.Id, q.CreationDate
    LIMIT 10
")


first_response <- dbGetQuery(con, "
   SELECT 
       q.Id AS question_id,
       q.CreationDate AS question_date,
       MIN(a.CreationDate) AS first_answer_date,
       24 * (julianday(MIN(a.CreationDate)) - julianday(q.CreationDate)) AS hours_to_first_answer
   FROM Posts AS q
   JOIN Posts AS a
       ON q.Id = a.ParentId
   WHERE q.PostTypeId = 1
     AND a.PostTypeId = 2
   GROUP BY q.Id, q.CreationDate
")

dbGetQuery(con, "
    SELECT Tag, COUNT(*) AS common_tags
    FROM TagPosts
    GROUP BY Tag
    ORDER BY common_tags DESC
    LIMIT 50
")

question_responses <- dbGetQuery(con, "
    SELECT 
        Id AS question_id,
        AnswerCount AS num_responses,
        CommentCount AS num_comments
    FROM Posts
    WHERE PostTypeId = 1
")



hist(question_responses$num_comments,
     main = "Distribution of Number of Comments per Question",
     xlab = "Number of Comments",
     ylab = "Number of Questions",
     breaks = 50)

hist(question_responses$num_responses,
     main = "Distribution of Responses per Question",
     xlab = "Number of Answers",
     ylab = "Number of Questions",
     breaks = 50,
     xlim = c(0, 20))

questions_by_year <- dbGetQuery(con, "
    SELECT 
        strftime('%Y', CreationDate) AS year,
        COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
    GROUP BY year
    ORDER BY year
")


posts_per_question <- dbGetQuery(con, "
    SELECT 
        strftime('%Y', CreationDate) AS year,
        Id AS question_id,
        AnswerCount + 1 AS posts_per_question
    FROM Posts
    WHERE PostTypeId = 1
")

head(posts_per_question)

# Question: How many posts are there per question per year?

posts_per_question <- dbGetQuery(con, "
    SELECT 
        strftime('%Y', CreationDate) AS year,
        Id AS question_id,
        AnswerCount + 1 AS posts_per_question
    FROM Posts
    WHERE PostTypeId = 1
")

library(ggplot2)

posts_per_question$year <- as.factor(posts_per_question$year)

ggplot(posts_per_question, aes(x = year, y = posts_per_question)) +
  geom_boxplot() +
  labs(
    title = "Distribution of Posts per Question by Year",
    x = "Year",
    y = "Posts per Question"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Question 11 

dbGetQuery(con, "
    SELECT COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
      AND (
          Title LIKE '%ANOVA%'
          OR Body LIKE '%ANOVA%'
      )
")

dbGetQuery(con, "
    SELECT 'Neural network' AS term, COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
      AND (
          Title LIKE '%Neural network%'
          OR Body LIKE '%Neural network%'
      )
")

dbGetQuery(con, "
    SELECT 'Neural network' AS term, COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
      AND (
          Title LIKE '%Neural network%'
          OR Body LIKE '%Neural network%'
      )
")

dbGetQuery(con, "
    SELECT 'boosting' AS term, COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
      AND (
          Title LIKE '%boosting%'
          OR Body LIKE '%boosting%'
      )
")

dbGetQuery(con, "
    SELECT 'bagging' AS term, COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
      AND (
          Title LIKE '%bagging%'
          OR Body LIKE '%bagging%'
      )
")

dbGetQuery(con, "
    SELECT 'clustering' AS term, COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
      AND (
          Title LIKE '%clustering%'
          OR Body LIKE '%clustering%'
      )
")

dbGetQuery(con, "
    SELECT 'multiple testing' AS term, COUNT(*) AS num_questions
    FROM Posts
    WHERE PostTypeId = 1
      AND (
          Title LIKE '%multiple testing%'
          OR Body LIKE '%multiple testing%'
      )
")


dbGetQuery(con, "
    SELECT COUNT(DISTINCT pl.PostId) AS num_related_or_duplicate_questions
    FROM PostLinks AS pl
    JOIN Posts AS p
        ON pl.PostId = p.Id
    WHERE pl.LinkTypeId IN (1, 3)
      AND p.PostTypeId = 1
")

linked_duplicate_questions <- dbGetQuery(con, "
    SELECT DISTINCT
        p.Id AS question_id,
        p.CreationDate AS question_date,
        p.AnswerCount AS num_responses,
        p.OwnerUserId,
        u.DisplayName,
        u.Reputation,
        u.CreationDate AS user_creation_date,
        pl.LinkTypeId
    FROM PostLinks AS pl
    JOIN Posts AS p
        ON pl.PostId = p.Id
    LEFT JOIN Users AS u
        ON p.OwnerUserId = u.Id
    WHERE pl.LinkTypeId IN (1, 3)
      AND p.PostTypeId = 1
")

summary(linked_duplicate_questions$num_responses)
summary(linked_duplicate_questions$Reputation)

question_accepted_answer_table <- dbGetQuery(con, "
    SELECT
        q.Title AS question,
        uq.DisplayName AS question_user,
        uq.CreationDate AS question_user_joined,
        uq.Location AS question_user_location,
        q.CreationDate AS question_posted_date,
        a.Body AS accepted_answer,
        a.CreationDate AS accepted_answer_posted_date,
        ua.DisplayName AS answer_user
    FROM Posts AS q
    JOIN Posts AS a
        ON q.AcceptedAnswerId = a.Id
    LEFT JOIN Users AS uq
        ON q.OwnerUserId = uq.Id
    LEFT JOIN Users AS ua
        ON a.OwnerUserId = ua.Id
    WHERE q.PostTypeId = 1
      AND a.PostTypeId = 2
      AND q.AcceptedAnswerId IS NOT NULL
      AND q.AcceptedAnswerId != 0
")

head(question_accepted_answer_table)

top75_users <- dbGetQuery(con, "
    SELECT
        a.OwnerUserId AS user_id,
        COUNT(*) AS num_accepted_answers,
        MIN(a.CreationDate) AS earliest_accepted_answer_date,
        MAX(a.CreationDate) AS most_recent_accepted_answer_date
    FROM Posts AS q
    JOIN Posts AS a
        ON q.AcceptedAnswerId = a.Id
    WHERE q.PostTypeId = 1
      AND a.PostTypeId = 2
      AND q.AcceptedAnswerId IS NOT NULL
      AND q.AcceptedAnswerId != 0
      AND a.OwnerUserId IS NOT NULL
    GROUP BY a.OwnerUserId
    ORDER BY num_accepted_answers DESC
    LIMIT 75
")

dbWriteTable(con, "top75_users_temp", top75_users, overwrite = TRUE)

top75_user_info <- dbGetQuery(con, "
    SELECT
        t.user_id,
        u.DisplayName AS display_name,
        u.CreationDate AS account_creation_date,
        u.Location AS location,
        t.num_accepted_answers,
        t.earliest_accepted_answer_date,
        t.most_recent_accepted_answer_date
    FROM top75_users_temp AS t
    LEFT JOIN Users AS u
        ON t.user_id = u.Id
    ORDER BY t.num_accepted_answers DESC
")

top75_badges <- dbGetQuery(con, "
    SELECT
        b.UserId AS user_id,
        COUNT(*) AS num_badges,
        GROUP_CONCAT(DISTINCT b.Name) AS badge_names
    FROM Badges AS b
    JOIN top75_users_temp AS t
        ON b.UserId = t.user_id
    GROUP BY b.UserId
")

top75_tags <- dbGetQuery(con, "
    SELECT
        a.OwnerUserId AS user_id,
        GROUP_CONCAT(DISTINCT tp.Tag) AS unique_tags
    FROM Posts AS q
    JOIN Posts AS a
        ON q.AcceptedAnswerId = a.Id
    JOIN TagPosts AS tp
        ON q.Id = tp.Id
    JOIN top75_users_temp AS t
        ON a.OwnerUserId = t.user_id
    WHERE q.PostTypeId = 1
      AND a.PostTypeId = 2
    GROUP BY a.OwnerUserId
")

library(dplyr)

final_top75_table <- top75_user_info %>%
  left_join(top75_badges, by = "user_id") %>%
  left_join(top75_tags, by = "user_id")

final_top75_table


question_relationships <- dbGetQuery(con, "
    SELECT
        p.Id AS question_id,
        COUNT(tp.Tag) AS num_tags,
        LENGTH(p.Body) AS question_length,
        p.AnswerCount AS num_answers,
        p.CommentCount AS num_comments,
        p.AnswerCount + p.CommentCount AS total_responses
    FROM Posts AS p
    LEFT JOIN TagPosts AS tp
        ON p.Id = tp.Id
    WHERE p.PostTypeId = 1
    GROUP BY p.Id, p.Body, p.AnswerCount, p.CommentCount
")
head(question_relationships)
summary(question_relationships)


bounty_analysis <- dbGetQuery(con, "
    SELECT
        q.Id AS question_id,

        CASE 
            WHEN b.PostId IS NOT NULL THEN 1 
            ELSE 0 
        END AS has_bounty,

        b.bounty_amount,

        q.AnswerCount AS num_answers,
        q.CommentCount AS num_comments,
        q.AnswerCount + q.CommentCount AS total_responses,

        CASE 
            WHEN q.AcceptedAnswerId IS NOT NULL AND q.AcceptedAnswerId != 0 THEN 1
            ELSE 0
        END AS has_accepted_answer,

        24 * (julianday(MIN(a.CreationDate)) - julianday(q.CreationDate)) AS hours_to_first_answer

    FROM Posts AS q

    LEFT JOIN Posts AS a
        ON q.Id = a.ParentId
       AND a.PostTypeId = 2
       AND a.CreationDate >= q.CreationDate

    LEFT JOIN (
        SELECT 
            PostId,
            MAX(BountyAmount) AS bounty_amount
        FROM Votes
        WHERE VoteTypeId = 8
        GROUP BY PostId
    ) AS b
        ON q.Id = b.PostId

    WHERE q.PostTypeId = 1

    GROUP BY 
        q.Id,
        q.AnswerCount,
        q.CommentCount,
        q.AcceptedAnswerId,
        q.CreationDate,
        b.PostId,
        b.bounty_amount
")