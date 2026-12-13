
#####################################################
# NAMED ENTITY RECOGNITION USING R AND SPACY
#####################################################

rm(list = ls())

library(spacyr)
library(dplyr)
library(ggplot2)

#####################################################
# STEP 1: INITIALIZE SPACY
#####################################################

spacy_initialize()

#####################################################
# STEP 2: CREATE NEWS DATA
#####################################################

news <- data.frame(
  
  text = c(
    
    "Elon Musk announced that Tesla will invest 5 billion dollars in a new electric vehicle factory in India. The factory will be established in Hyderabad by December 2027.",
    
    "Google and Microsoft are expanding their artificial intelligence research centres in Bengaluru and Hyderabad. Sundar Pichai said that Google plans to recruit 2000 engineers in India.",
    
    "Prime Minister Narendra Modi met US President Joe Biden in New Delhi on 15 January 2025. The leaders discussed trade, climate change, technology and international cooperation.",
    
    "Apple launched its new iPhone in California on 10 September 2025. The product includes advanced artificial intelligence features and will cost approximately 1200 dollars.",
    
    "The International Cricket Council announced that India will host the Cricket World Cup in 2027. Virat Kohli and Rohit Sharma are expected to participate in the tournament.",
    
    "Amazon invested 2 billion dollars in cloud computing infrastructure in Singapore. CEO Andy Jassy stated that the investment will create thousands of employment opportunities.",
    
    "NASA and SpaceX successfully launched a satellite from Florida on 20 March 2025. The mission aims to study climate change and atmospheric conditions.",
    
    "The United Nations organised an international climate conference in Paris. Leaders from France, Germany, Japan and Brazil discussed renewable energy and sustainable development."
    
  ),
  
  stringsAsFactors = FALSE
)

#####################################################
# STEP 3: EXTRACT NAMED ENTITIES
#####################################################

entities <- spacy_extract_entity(news$text)

# Display original output
print(entities)

# Check actual column names
print(names(entities))

#####################################################
# STEP 4: STANDARDIZE COLUMN NAMES
#####################################################

# Based on the output structure shown in your screenshot:
# Column 1 = Document ID
# Column 2 = Entity
# Column 3 = Entity Type

entities <- as.data.frame(entities)

if (ncol(entities) < 3) {
  stop("The extracted data has fewer than three columns.")
}

names(entities)[1:3] <- c(
  "doc_id",
  "entity",
  "entity_type"
)

# Convert entity columns to character
entities$entity <- as.character(entities$entity)
entities$entity_type <- as.character(entities$entity_type)

#####################################################
# STEP 5: DISPLAY EXTRACTED ENTITIES
#####################################################

cat("\nEXTRACTED NAMED ENTITIES\n")

print(
  entities %>%
    select(doc_id, entity, entity_type)
)

#####################################################
# STEP 6: COUNT ENTITY TYPES
#####################################################

entity_summary <- entities %>%
  count(entity_type, sort = TRUE)

cat("\nENTITY TYPE FREQUENCY\n")

print(entity_summary)

#####################################################
# STEP 7: BAR CHART OF ENTITY TYPES
#####################################################

p1 <- ggplot(
  entity_summary,
  aes(x = reorder(entity_type, n), y = n)
) +
  
  geom_col(fill = "steelblue") +
  
  coord_flip() +
  
  labs(
    title = "Frequency of Named Entity Types",
    x = "Entity Type",
    y = "Frequency"
  ) +
  
  theme_minimal()

print(p1)

#####################################################
# STEP 8: TOP 15 FREQUENT ENTITIES
#####################################################

top_entities <- entities %>%
  count(entity, sort = TRUE) %>%
  slice_head(n = 15)

cat("\nTOP 15 ENTITIES\n")

print(top_entities)

#####################################################
# STEP 9: TOP ENTITIES BAR CHART
#####################################################

p2 <- ggplot(
  top_entities,
  aes(x = reorder(entity, n), y = n)
) +
  
  geom_col(fill = "darkgreen") +
  
  coord_flip() +
  
  labs(
    title = "Top 15 Frequently Mentioned Entities",
    x = "Entity",
    y = "Frequency"
  ) +
  
  theme_minimal()

print(p2)

#####################################################
# STEP 10: PIE CHART
#####################################################

p3 <- ggplot(
  entity_summary,
  aes(x = "", y = n, fill = entity_type)
) +
  
  geom_col(width = 1) +
  
  coord_polar("y") +
  
  labs(
    title = "Distribution of Named Entity Categories",
    fill = "Entity Type"
  ) +
  
  theme_void()

print(p3)

#####################################################
# STEP 11: UNIQUE ENTITY TABLE
#####################################################

entity_table <- entities %>%
  select(entity, entity_type) %>%
  distinct() %>%
  arrange(entity_type, entity)

print(entity_table)

#####################################################
# STEP 12: SAVE RESULTS
#####################################################

write.csv(
  entities,
  "NER_Extracted_Entities.csv",
  row.names = FALSE
)

#####################################################
# END
#####################################################

