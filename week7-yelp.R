rm(list=ls())

# library(dplyr)
# yelp = read.csv("yelp.csv")
# yelp_business = read.csv("yelp_business.csv")
# 
# # map code.
# library(ggplot2)
# library(mapview)
# 
# mapview(yelp_business, xcol = "longitude", ycol = "latitude", crs = 4326, 
#         legend = TRUE, map.types = "Esri.WorldTopoMap")
# 
# # Sample data frame with latitude and longitude
# ggplot() +
#   borders("world", colour = "gray50", fill = "gray90") +  # Base map of the US
#   geom_point(data = yelp_business, aes(x = longitude, y = latitude), color = "blue", size = 2, alpha = 0.7) +
#   labs(title = "Map with Data Points") +
#   coord_fixed(1.3) +  # Fix aspect ratio
#   theme_minimal()
# 
# 
# review.txt = 
#   paste("Is this a useful review?", yelp$text[2], ". Answer yes or no.")
# 
# load("api_key.rda")
# 
# gpt_request = function(prompt) {
#   library(httr)
#   library(jsonlite)
#   response <- POST(
#     url = "https://api.openai.com/v1/chat/completions", 
#     add_headers(Authorization = paste("Bearer", apiKey)),
#     content_type_json(),
#     encode = "json",
#     body = list(
#       model = "gpt-4o",
#       temperature = 1,
#       messages = list(list(
#         role = "user", 
#         content = prompt
#       ))
#     )
#   )
#   return(content(response)$choices[[1]]$message$content)
# }
# # ask GPT
# response = gpt_request(review.txt)
# 
# get_gpt_ratings = function(txt) {
#   response = gpt_request(txt)
#   print(response)
#   # a = as.numeric(unlist(strsplit(response, ",")))
#   a = as.character(unlist(strsplit(response, ",")))
#   a = as.vector(sapply(a, function(s)  gsub("\\s+", "", s)))
#   return(a)
# }
# 
# # Make a small subset and populate with GPT ratings
# yelp_subset = yelp[sample(1:nrow(yelp), 30, replace = F), ]
# 
# save(yelp_subset, file="yelp_subset.rda")
# X = matrix(0, nrow=0, ncol=5)
# # colnames(X) = c("food_quality",  "service_quality", "ambiance",  "value_for_money", "recommendations")
# 
# input = c()
# output = c()
# 
# for(i in 1:nrow(yelp_subset)) {
#   print(paste("i = ", i, " out of ", nrow(yelp_subset)))
#   # review.txt = 
#   #   paste("Suppose you are a prospective business customer and you read the following review.",
#   #         "Answer yes/no on whether the review has useful information about that business regarding:", 
#   # "(i) Service Quality, (ii) a particular positive event, (iii) a particular negative event", 
#   # "(iv) prices or value for money, (v) offers a strong recommendation to use or avoid the business.",
#   # "Only give yes/no answers separted by commas.",
#   #         "Review text:", yelp_subset$text[i])
#   
#   review.txt = 
#     paste("Suppose you are a prospective business customer and you read the following review.",
#           "Answer yes/no on whether the review:", 
#           "(i) gives details about particular events", 
#           "(ii) is written in a concise and clear manner without many grammatical mistakes", 
#           "(iii) is informative about the context (location, time, occasion)",
#           "(iv) is informative about the quality of service, ", 
#           " (v) is informative about prices",
#           "Only give yes/no answers in lowercase separted by commas.",
#           "Review text:", yelp_subset$text[i])
#   
#   vals = get_gpt_ratings(review.txt)
#   X = rbind(X, vals)
#   save(X, file="gpt_ratings.rda")
#   print(yelp_subset$text[i])
#   print(vals)
#  
#   total_review = (yelp_business %>% filter(business_id==yelp_subset$business_id[i]) %>% pull(review_count))[1]
#   y = log(1+round(100*yelp_subset$useful[i]/total_review, 2))
#   
#   input = c(input, sum(vals=="yes"))
#   output = c(output, y)
#   
#   print(paste(">> Useful=", y))
#   par(mfrow=c(3, 2))
#   boxplot(output ~ X[,1], main="detailed", ylab="useful")
#   boxplot(output ~ X[,2], main="concise", ylab="useful")
#   boxplot(output ~ X[,3], main="context", ylab="useful")
#   boxplot(output ~ X[,4], main="quality of service", ylab="useful")
#   boxplot(output ~ X[,5], main="prices", ylab="useful")
#   boxplot(output ~ input, ylab="useful", xlab="sum X")
# }
# 
# # Create large data.set
# main_df = yelp_subset %>% left_join(yelp_business, by=c("business_id"="business_id"))
# main_df = main_df %>% select(review_id, stars.x, stars.y, useful, review_count, city, name)
# main_df = main_df %>% rename("review_stars"="stars.x", "review_business"="stars.y")
#   
# rownames(X) = NULL
# colnames(X)= c("detailed", "concise", "context", "quality_of_service", "prices")
# main_df = cbind(main_df, X)
# main_df = main_df %>% mutate(across(all_of(colnames(X)), ~as.factor(.x)))
# head(main_df)
# 
# save(main_df, file="yelp_gpt_n1000.rda")

# 
load("yelp_gpt_n1000.rda")
library(nnet)
main_df$Useful_Review = cut( log(1+main_df$useful/main_df$review_count), 
                            breaks = c(-Inf, 0, 0.005, 0.02, 0.07, Inf), 
                            labels=c("LLow", "Low", "Medium", "High", "VeryHigh"))
table(main_df$Useful_Review)
# boxplot(log(1+main_df$useful/main_df$review_count) ~ main_df$Useful_Review)
# main_df = main_df %>% na.omit
fit = multinom(Useful_Review ~ detailed + context + prices, main_df)

summary(fit)

s = summary(fit)
round(exp(coef(fit)), 2)
# p-values
round(2*pnorm(-abs(s$coefficients / s$standard.errors)), 3)

# fit
mlogit.probs = fit$fitted.values
head(round(mlogit.probs, 3))

preds = predict(fit, newdata = main_df, type="class")
table(main_df$Useful_Review, preds)

