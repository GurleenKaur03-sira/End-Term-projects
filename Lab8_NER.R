
################################################
# NAMED ENTITY RECOGNITION USING R
# WITH VISUALIZATION
################################################
#install.packages("spacyr")

# 1. Load packages

library(spacyr)
library(dplyr)
library(ggplot2)


# 2. Initialize spaCy
spacy_install()
spacy_download_langmodel("en_core_web_sm")
spacy_initialize()
rm(list = ls())

# 3. Create sample news text

news <- data.frame(
  
  doc_id = "1",
  
  text = paste(
    "NVIDIA, one of the world's leading technology companies, is expanding its artificial intelligence (AI) computing infrastructure to meet the rapidly increasing demand for advanced computing technologies. The company's CEO, Jensen Huang, highlighted the importance of generative artificial intelligence, accelerated computing, and high-performance graphics processing units (GPUs) during a technology conference in California.

NVIDIA is developing advanced GPU architectures designed to support applications in healthcare, autonomous vehicles, robotics, financial services, scientific research, and cloud computing. Its latest computing platforms are expected to improve the speed and efficiency of training large language models and other complex AI systems. Major technology companies, including Microsoft, Google, Amazon, and Meta, are investing heavily in AI infrastructure and using NVIDIA's computing platforms to develop their own artificial intelligence services.

The company is also strengthening its presence in India, where cities such as Bengaluru, Hyderabad, Mumbai, and New Delhi are emerging as important technology and research centres. NVIDIA is collaborating with Indian universities, research institutions, and technology companies to support AI education, semiconductor research, and innovation. These initiatives could create new employment opportunities for engineers, researchers, and data scientists.

In October 2025, NVIDIA's growing market presence attracted significant attention from global investors and technology analysts. The company continues to explore opportunities in data centres, autonomous systems, and advanced semiconductor technologies. Jensen Huang believes that artificial intelligence will become an essential part of almost every industry, transforming how businesses operate and how people interact with technology.

With increasing investments from the United States, India, Japan, and other countries, NVIDIA is expected to remain an important participant in the global AI ecosystem. Its developments in GPU technology and accelerated computing may influence the future of healthcare, education, transportation, manufacturing, and scientific discovery."
  ),
  
  stringsAsFactors = FALSE
)


# 4. Perform NER

entities <- spacy_extract_entity(
  news,
  doc_id = "doc_id",
  text = "text"
)


# 5. Inspect extracted data

print(entities)

cat("\nColumn names:\n")
print(names(entities))


# 6. Standardize entity column names

# Identify entity text column
entity_col <- intersect(
  c("entity", "text", "word"),
  names(entities)
)

# Identify entity category column
type_col <- intersect(
  c("entity_type", "type", "label", "ent_type"),
  names(entities)
)

if (length(entity_col) == 0 || length(type_col) == 0) {
  stop("Could not identify entity columns. Check names(entities).")
}

# Rename columns
names(entities)[
  match(entity_col[1], names(entities))
] <- "entity"

names(entities)[
  match(type_col[1], names(entities))
] <- "entity_type"


# 7. Extract person names

persons <- entities %>%
  filter(entity_type == "PERSON")

cat("\nPERSON NAMES:\n")
print(persons)


# 8. Extract organizations

organizations <- entities %>%
  filter(entity_type == "ORG")

cat("\nORGANIZATIONS:\n")
print(organizations)


# 9. Extract locations

locations <- entities %>%
  filter(entity_type %in% c("GPE", "LOC"))

cat("\nLOCATIONS:\n")
print(locations)


# 10. Extract dates

dates <- entities %>%
  filter(entity_type == "DATE")

cat("\nDATES:\n")
print(dates)


# 11. Extract monetary values

money <- entities %>%
  filter(entity_type == "MONEY")

cat("\nMONEY:\n")
print(money)


# 12. Calculate entity frequency

entity_frequency <- entities %>%
  
  group_by(entity_type) %>%
  
  summarise(
    Frequency = n(),
    .groups = "drop"
  ) %>%
  
  arrange(desc(Frequency))

print(entity_frequency)


# 13. VISUALIZATION 1: ENTITY CATEGORY FREQUENCY

p1 <- ggplot(
  entity_frequency,
  aes(
    x = reorder(entity_type, Frequency),
    y = Frequency
  )
) +
  
  geom_col(fill = "steelblue") +
  
  coord_flip() +
  
  labs(
    title = "NER: Entity Category Frequency",
    x = "Entity Type",
    y = "Frequency"
  ) +
  
  theme_minimal()

print(p1)


# 14. VISUALIZATION 2: INDIVIDUAL ENTITY FREQUENCY

entity_count <- entities %>%
  
  count(entity, sort = TRUE)

p2 <- ggplot(
  entity_count,
  aes(
    x = reorder(entity, n),
    y = n
  )
) +
  
  geom_col(fill = "darkgreen") +
  
  coord_flip() +
  
  labs(
    title = "Frequency of Named Entities",
    x = "Named Entity",
    y = "Frequency"
  ) +
  
  theme_minimal()

print(p2)


# 15. VISUALIZATION 3: PIE CHART

p3 <- ggplot(
  entity_frequency,
  aes(
    x = "",
    y = Frequency,
    fill = entity_type
  )
) +
  
  geom_col(width = 1) +
  
  coord_polar(theta = "y") +
  
  labs(
    title = "Distribution of Entity Categories",
    fill = "Entity Type"
  ) +
  
  theme_void()

print(p3)


# 16. EXPORT RESULTS

write.csv(
  entities,
  "NER_Results.csv",
  row.names = FALSE
)

write.csv(
  entity_frequency,
  "NER_Frequency.csv",
  row.names = FALSE
)


################################################
# END OF NER PROGRAM
################################################

cat("\nNER ANALYSIS COMPLETED!\n")

