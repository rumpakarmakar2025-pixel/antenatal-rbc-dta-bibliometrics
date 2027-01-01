
############################################################
# COMPLETE BIBLIOMETRIC ANALYSIS
#
# Research Topic:
# Predictive Accuracy of Antenatal Maternal Red Blood Cell
# Antibody Screening and Antibody Titers for Early
# Identification of Neonatal Jaundice and
# Severe Hyperbilirubinemia
#
# Databases:
# 1. PubMed
# 2. OpenAlex
# 3. Cochrane Library
#
# Single R Script
############################################################


############################################################
# STEP 1: INSTALL AND LOAD PACKAGES
############################################################

packages <- c(
  "bibliometrix",
  "dplyr",
  "readr",
  "stringr",
  "tidyr",
  "purrr",
  "openxlsx",
  "tibble",
  "ggplot2",
  "jsonlite"
)

for (p in packages) {
  
  if (!requireNamespace(p, quietly = TRUE)) {
    
    install.packages(
      p,
      dependencies = TRUE
    )
    
  }
  
}

invisible(
  lapply(
    packages,
    library,
    character.only = TRUE
  )
)

cat("\nPackages loaded successfully.\n")

cat(
  "Bibliometrix version:",
  as.character(packageVersion("bibliometrix")),
  "\n"
)


############################################################
# STEP 2: CREATE OUTPUT FOLDERS
############################################################

folders <- c(
  "Data/Processed",
  "Results/Tables",
  "Results/Plots",
  "Results/Reports"
)

for (folder in folders) {
  
  dir.create(
    folder,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
}


############################################################
# STEP 3: SELECT DATABASE FILES
############################################################

cat("\nSELECT YOUR DATABASE FILES\n")

cat("\n1. Select PubMed NBIB file.\n")

pubmed_file <- file.choose()

cat("\n2. Select OpenAlex CSV file.\n")

openalex_file <- file.choose()

cat("\n3. Select Cochrane CSV file.\n")

cochrane_file <- file.choose()


############################################################
# STEP 4: VERIFY FILES
############################################################

input_files <- c(
  pubmed_file,
  openalex_file,
  cochrane_file
)

if (!all(file.exists(input_files))) {
  
  stop("One or more selected files cannot be found.")
  
}

cat("\nAll database files selected successfully.\n")


############################################################
# STEP 5: HELPER FUNCTIONS
############################################################

get_col <- function(data, alternatives) {
  
  matched <- which(
    tolower(names(data)) %in%
      tolower(alternatives)
  )
  
  if (length(matched) == 0) {
    
    return(
      rep(NA_character_, nrow(data))
    )
    
  }
  
  x <- data[[matched[1]]]
  
  if (is.list(x)) {
    
    x <- vapply(
      x,
      function(z) {
        
        if (is.null(z) || length(z) == 0) {
          return(NA_character_)
        }
        
        paste(
          as.character(unlist(z)),
          collapse = "; "
        )
        
      },
      character(1)
    )
    
  } else {
    
    x <- as.character(x)
    
  }
  
  x
  
}


get_year <- function(x) {
  
  x <- as.character(x)
  
  year <- stringr::str_extract(
    x,
    "(19|20)[0-9]{2}"
  )
  
  suppressWarnings(
    as.integer(year)
  )
  
}


clean_title <- function(x) {
  
  x <- tolower(as.character(x))
  
  x <- stringr::str_replace_all(
    x,
    "[^a-z0-9]",
    " "
  )
  
  stringr::str_squish(x)
  
}


clean_blank <- function(x) {
  
  x <- as.character(x)
  
  x <- stringr::str_trim(x)
  
  x[x == ""] <- NA_character_
  
  x
  
}


extract_openalex_authors <- function(x) {
  
  if (is.na(x) || x == "") {
    return(NA_character_)
  }
  
  tryCatch({
    
    parsed <- jsonlite::fromJSON(
      x,
      simplifyVector = FALSE
    )
    
    if (is.null(parsed)) {
      return(NA_character_)
    }
    
    author_names <- vapply(
      parsed,
      function(item) {
        
        if (
          !is.null(item$author) &&
          !is.null(item$author$display_name)
        ) {
          
          return(
            item$author$display_name
          )
          
        }
        
        NA_character_
        
      },
      character(1)
    )
    
    author_names <- author_names[
      !is.na(author_names)
    ]
    
    paste(
      author_names,
      collapse = "; "
    )
    
  }, error = function(e) {
    
    NA_character_
    
  })
  
}


############################################################
# STEP 6: IMPORT PUBMED
############################################################

cat("\nImporting PubMed records...\n")

M_pubmed <- bibliometrix::convert2df(
  file = pubmed_file,
  dbsource = "pubmed",
  format = "pubmed"
)

M_pubmed <- as.data.frame(M_pubmed)

cat(
  "PubMed records:",
  nrow(M_pubmed),
  "\n"
)

cat("\nPubMed column names:\n")

print(names(M_pubmed))


############################################################
# STEP 7: IMPORT OPENALEX
############################################################

cat("\nImporting OpenAlex records...\n")

openalex_raw <- readr::read_csv(
  openalex_file,
  show_col_types = FALSE,
  guess_max = 10000
)

openalex_raw <- as.data.frame(openalex_raw)

cat(
  "OpenAlex records:",
  nrow(openalex_raw),
  "\n"
)

cat("\nOpenAlex column names:\n")

print(names(openalex_raw))


############################################################
# STEP 8: IMPORT COCHRANE
############################################################

cat("\nImporting Cochrane records...\n")

cochrane_raw <- readr::read_csv(
  cochrane_file,
  show_col_types = FALSE,
  guess_max = 10000
)

cochrane_raw <- as.data.frame(cochrane_raw)

cat(
  "Cochrane records:",
  nrow(cochrane_raw),
  "\n"
)

cat("\nCochrane column names:\n")

print(names(cochrane_raw))


############################################################
# STEP 9: STANDARDISE PUBMED
############################################################

pubmed <- tibble::tibble(
  
  AU = get_col(
    M_pubmed,
    c("AU")
  ),
  
  TI = get_col(
    M_pubmed,
    c("TI")
  ),
  
  SO = get_col(
    M_pubmed,
    c("SO", "JT")
  ),
  
  PY = get_year(
    get_col(M_pubmed, c("PY", "DP"))
  ),
  
  DI = get_col(
    M_pubmed,
    c("DI", "DOI")
  ),
  
  AB = get_col(
    M_pubmed,
    c("AB")
  ),
  
  DE = get_col(
    M_pubmed,
    c("DE")
  ),
  
  ID = get_col(
    M_pubmed,
    c("ID")
  ),
  
  C1 = get_col(
    M_pubmed,
    c("C1", "AD")
  ),
  
  CR = get_col(
    M_pubmed,
    c("CR")
  ),
  
  TC = suppressWarnings(
    as.numeric(
      get_col(M_pubmed, c("TC"))
    )
  ),
  
  DT = get_col(
    M_pubmed,
    c("DT", "PT")
  ),
  
  LA = get_col(
    M_pubmed,
    c("LA")
  ),
  
  DB = "PubMed",
  
  UT = get_col(
    M_pubmed,
    c("UT", "PMID")
  )
  
)


############################################################
# STEP 10: STANDARDISE OPENALEX
############################################################

openalex_author_field <- get_col(
  openalex_raw,
  c(
    "author_names",
    "authors",
    "author",
    "authorships"
  )
)

authorship_column <- which(
  tolower(names(openalex_raw)) == "authorships"
)

if (length(authorship_column) > 0) {
  
  openalex_author_field <- vapply(
    openalex_raw[[authorship_column[1]]],
    extract_openalex_authors,
    character(1)
  )
  
}


openalex <- tibble::tibble(
  
  AU = openalex_author_field,
  
  TI = get_col(
    openalex_raw,
    c("title", "display_name", "work_title")
  ),
  
  SO = get_col(
    openalex_raw,
    c(
      "publication_name",
      "source",
      "journal",
      "host_venue"
    )
  ),
  
  PY = get_year(
    get_col(
      openalex_raw,
      c(
        "publication_year",
        "year",
        "publication_date"
      )
    )
  ),
  
  DI = get_col(
    openalex_raw,
    c("doi")
  ),
  
  AB = get_col(
    openalex_raw,
    c("abstract")
  ),
  
  DE = get_col(
    openalex_raw,
    c("keywords", "keyword")
  ),
  
  ID = get_col(
    openalex_raw,
    c("concepts", "topics")
  ),
  
  C1 = get_col(
    openalex_raw,
    c("institutions", "affiliations")
  ),
  
  CR = NA_character_,
  
  TC = suppressWarnings(
    as.numeric(
      get_col(
        openalex_raw,
        c("cited_by_count", "citation_count")
      )
    )
  ),
  
  DT = get_col(
    openalex_raw,
    c("type", "document_type")
  ),
  
  LA = get_col(
    openalex_raw,
    c("language")
  ),
  
  DB = "OpenAlex",
  
  UT = get_col(
    openalex_raw,
    c("id", "openalex_id")
  )
  
)


############################################################
# STEP 11: STANDARDISE COCHRANE
############################################################

cochrane <- tibble::tibble(
  
  AU = get_col(
    cochrane_raw,
    c("Authors", "Author", "authors", "author")
  ),
  
  TI = get_col(
    cochrane_raw,
    c(
      "Title",
      "Article Title",
      "Record Title",
      "title"
    )
  ),
  
  SO = get_col(
    cochrane_raw,
    c(
      "Source",
      "Journal",
      "Publication",
      "source"
    )
  ),
  
  PY = get_year(
    get_col(
      cochrane_raw,
      c(
        "Year",
        "Publication Year",
        "Date",
        "Publication Date"
      )
    )
  ),
  
  DI = get_col(
    cochrane_raw,
    c("DOI", "doi")
  ),
  
  AB = get_col(
    cochrane_raw,
    c("Abstract", "Description", "abstract")
  ),
  
  DE = get_col(
    cochrane_raw,
    c("Keywords", "Keyword", "keywords")
  ),
  
  ID = NA_character_,
  
  C1 = get_col(
    cochrane_raw,
    c("Affiliation", "Institution", "affiliation")
  ),
  
  CR = NA_character_,
  
  TC = NA_real_,
  
  DT = get_col(
    cochrane_raw,
    c("Document Type", "Record Type", "Type")
  ),
  
  LA = get_col(
    cochrane_raw,
    c("Language", "language")
  ),
  
  DB = "Cochrane",
  
  UT = get_col(
    cochrane_raw,
    c("Accession Number", "Record ID", "ID")
  )
  
)


############################################################
# STEP 12: CLEAN DATA
############################################################

clean_dataset <- function(data) {
  
  data %>%
    mutate(
      across(
        where(is.character),
        clean_blank
      )
    ) %>%
    mutate(
      TI = as.character(TI),
      PY = suppressWarnings(as.integer(PY)),
      TC = suppressWarnings(as.numeric(TC))
    )
  
}

pubmed <- clean_dataset(pubmed)

openalex <- clean_dataset(openalex)

cochrane <- clean_dataset(cochrane)


############################################################
# STEP 13: DATABASE RECORD COUNTS
############################################################

database_counts <- data.frame(
  
  Database = c(
    "PubMed",
    "OpenAlex",
    "Cochrane"
  ),
  
  Records = c(
    nrow(pubmed),
    nrow(openalex),
    nrow(cochrane)
  )
  
)

database_counts <- bind_rows(
  database_counts,
  data.frame(
    Database = "Total",
    Records = sum(database_counts$Records)
  )
)

print(database_counts)

openxlsx::write.xlsx(
  database_counts,
  "Results/Tables/01_Database_Record_Counts.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 14: COMBINE DATABASES
############################################################

combined <- bind_rows(
  pubmed,
  openalex,
  cochrane
)

combined <- combined %>%
  mutate(
    TI = as.character(TI),
    title_clean = clean_title(TI),
    DI = str_to_lower(
      str_remove(
        as.character(DI),
        "^https?://doi.org/"
      )
    )
  )

cat(
  "\nTotal combined records:",
  nrow(combined),
  "\n"
)


############################################################
# STEP 15: REMOVE MISSING TITLES
############################################################

combined <- combined %>%
  filter(
    !is.na(TI),
    TI != "",
    title_clean != ""
  )

cat(
  "Records with valid titles:",
  nrow(combined),
  "\n"
)


############################################################
# STEP 16: DUPLICATE AUDIT
############################################################

duplicate_audit <- combined %>%
  group_by(title_clean) %>%
  mutate(
    title_match_count = n()
  ) %>%
  ungroup() %>%
  group_by(DI) %>%
  mutate(
    doi_match_count = ifelse(
      is.na(DI) | DI == "",
      1,
      n()
    )
  ) %>%
  ungroup() %>%
  mutate(
    possible_duplicate =
      title_match_count > 1 |
      doi_match_count > 1
  )

# Keep the most complete record for each exact DOI.
# For records without DOI, use cleaned title.

deduplicated <- combined %>%
  mutate(
    has_abstract = !is.na(AB) & AB != "",
    has_doi = !is.na(DI) & DI != "",
    dedup_key = ifelse(
      has_doi,
      paste0("doi:", DI),
      paste0("title:", title_clean)
    )
  ) %>%
  arrange(
    desc(has_abstract),
    desc(has_doi)
  ) %>%
  distinct(
    dedup_key,
    .keep_all = TRUE
  )

cat(
  "\nRecords before deduplication:",
  nrow(combined),
  "\n"
)

cat(
  "Records after deduplication:",
  nrow(deduplicated),
  "\n"
)


############################################################
# STEP 17: SCREENING FLAGS
############################################################

screening_data <- deduplicated %>%
  mutate(
    
    searchable_text = str_to_lower(
      paste(TI, AB, DE, ID)
    ),
    
    maternal_match = str_detect(
      searchable_text,
      "maternal|antenatal|pregnan|mother"
    ),
    
    antibody_match = str_detect(
      searchable_text,
      paste(
        "antibody",
        "alloantibod",
        "red blood cell",
        "blood group",
        "indirect coombs",
        "indirect antiglobulin",
        "coombs test",
        "isoimmun",
        sep = "|"
      )
    ),
    
    neonatal_match = str_detect(
      searchable_text,
      paste(
        "neonat",
        "newborn",
        "infant",
        "hyperbilirubin",
        "jaundice",
        "bilirubin",
        "haemolytic",
        "hemolytic",
        sep = "|"
      )
    ),
    
    incompatibility_match = str_detect(
      searchable_text,
      paste(
        "abo incompatib",
        "rh incompatib",
        "blood group incompatib",
        "haemolytic disease",
        "hemolytic disease",
        "erythroblastosis",
        "hdfn",
        sep = "|"
      )
    ),
    
    potential_relevance =
      maternal_match &
      antibody_match &
      neonatal_match
    
  )


############################################################
# STEP 18: EXPORT SCREENING AND DUPLICATE FILES
############################################################

openxlsx::write.xlsx(
  screening_data,
  "Results/Tables/02_Screening_Dataset.xlsx",
  overwrite = TRUE
)

openxlsx::write.xlsx(
  duplicate_audit,
  "Results/Tables/03_Duplicate_Audit.xlsx",
  overwrite = TRUE
)

openxlsx::write.xlsx(
  deduplicated,
  "Results/Tables/04_Deduplicated_Dataset.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 19: SAVE COMBINED DATASET
############################################################

write.csv(
  deduplicated,
  "Data/Processed/Combined_Dataset.csv",
  row.names = FALSE,
  na = ""
)

saveRDS(
  deduplicated,
  "Data/Processed/Combined_Dataset.rds"
)


############################################################
# STEP 20: PUBMED BIBLIOMETRIC ANALYSIS
############################################################

# Use the properly converted PubMed object.
# Do not manually assign bibliometrixDB class.

cat("\nStarting PubMed bibliometric analysis...\n")

pubmed_results <- bibliometrix::biblioAnalysis(
  M_pubmed,
  sep = ";"
)

pubmed_summary <- summary(
  pubmed_results,
  k = 20,
  pause = FALSE
)

capture.output(
  pubmed_summary,
  file = "Results/Reports/PubMed_Bibliometric_Summary.txt"
)

saveRDS(
  pubmed_results,
  "Results/Reports/PubMed_Bibliometric_Results.rds"
)


############################################################
# STEP 21: ANNUAL SCIENTIFIC PRODUCTION
############################################################

annual_production <- deduplicated %>%
  filter(!is.na(PY)) %>%
  count(
    PY,
    name = "Publications"
  ) %>%
  arrange(PY)

openxlsx::write.xlsx(
  annual_production,
  "Results/Tables/05_Annual_Production.xlsx",
  overwrite = TRUE
)

if (nrow(annual_production) > 0) {
  
  annual_plot <- ggplot(
    annual_production,
    aes(
      x = PY,
      y = Publications
    )
  ) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2) +
    labs(
      title = "Annual Scientific Production",
      x = "Publication Year",
      y = "Number of Publications"
    ) +
    theme_minimal()
  
  ggsave(
    "Results/Plots/01_Annual_Production.png",
    annual_plot,
    width = 9,
    height = 5,
    dpi = 300
  )
  
}


############################################################
# STEP 22: TOP PUBLICATION SOURCES
############################################################

top_sources <- deduplicated %>%
  filter(!is.na(SO), SO != "") %>%
  count(
    SO,
    sort = TRUE,
    name = "Publications"
  ) %>%
  slice_head(n = 20)

openxlsx::write.xlsx(
  top_sources,
  "Results/Tables/06_Top_Sources.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 23: TOP AUTHORS
############################################################

top_authors <- deduplicated %>%
  filter(!is.na(AU), AU != "") %>%
  separate_rows(
    AU,
    sep = ";"
  ) %>%
  mutate(
    AU = str_trim(AU)
  ) %>%
  filter(
    !is.na(AU),
    AU != ""
  ) %>%
  count(
    AU,
    sort = TRUE,
    name = "Publications"
  ) %>%
  slice_head(n = 20)

openxlsx::write.xlsx(
  top_authors,
  "Results/Tables/07_Top_Authors.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 24: TOP CITED DOCUMENTS
############################################################

top_cited <- deduplicated %>%
  mutate(
    TC = suppressWarnings(as.numeric(TC))
  ) %>%
  filter(!is.na(TC)) %>%
  arrange(desc(TC)) %>%
  select(
    TI,
    AU,
    SO,
    PY,
    DI,
    TC,
    DB
  ) %>%
  slice_head(n = 20)

openxlsx::write.xlsx(
  top_cited,
  "Results/Tables/08_Top_Cited_Documents.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 25: KEYWORD FREQUENCY
############################################################

keyword_frequency <- deduplicated %>%
  select(DE, ID) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Keyword_Source",
    values_to = "Keyword"
  ) %>%
  filter(
    !is.na(Keyword),
    Keyword != ""
  ) %>%
  separate_rows(
    Keyword,
    sep = ";"
  ) %>%
  mutate(
    Keyword = str_trim(Keyword)
  ) %>%
  filter(
    Keyword != ""
  ) %>%
  count(
    Keyword,
    sort = TRUE,
    name = "Frequency"
  )

openxlsx::write.xlsx(
  keyword_frequency,
  "Results/Tables/09_Keyword_Frequency.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 26: KEYWORD FREQUENCY PLOT
############################################################

keyword_plot_data <- keyword_frequency %>%
  slice_head(n = 20) %>%
  mutate(
    Keyword = reorder(
      Keyword,
      Frequency
    )
  )

if (nrow(keyword_plot_data) > 0) {
  
  keyword_plot <- ggplot(
    keyword_plot_data,
    aes(
      x = Keyword,
      y = Frequency
    )
  ) +
    geom_col() +
    coord_flip() +
    labs(
      title = "Most Frequent Keywords",
      x = "Keywords",
      y = "Frequency"
    ) +
    theme_minimal()
  
  ggsave(
    "Results/Plots/02_Keyword_Frequency.png",
    keyword_plot,
    width = 9,
    height = 7,
    dpi = 300
  )
  
}


############################################################
# STEP 27: DOCUMENT TYPE ANALYSIS
############################################################

document_types <- deduplicated %>%
  filter(!is.na(DT), DT != "") %>%
  count(
    DT,
    sort = TRUE,
    name = "Records"
  )

openxlsx::write.xlsx(
  document_types,
  "Results/Tables/10_Document_Types.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 28: DATABASE CONTRIBUTION
############################################################

database_contribution <- deduplicated %>%
  count(
    DB,
    name = "Records"
  ) %>%
  arrange(desc(Records))

openxlsx::write.xlsx(
  database_contribution,
  "Results/Tables/11_Database_Contribution.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 29: PUBLICATION YEAR RANGE
############################################################

year_summary <- deduplicated %>%
  filter(!is.na(PY)) %>%
  summarise(
    First_Year = min(PY),
    Latest_Year = max(PY),
    Records_With_Year = n()
  )

openxlsx::write.xlsx(
  year_summary,
  "Results/Tables/12_Publication_Year_Range.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 30: FINAL REPORT
############################################################

final_report <- data.frame(
  
  Metric = c(
    "PubMed imported",
    "OpenAlex imported",
    "Cochrane imported",
    "Total before deduplication",
    "Records after removing missing titles",
    "Records after deduplication",
    "Potentially relevant records",
    "Records with publication year"
  ),
  
  Value = c(
    nrow(pubmed),
    nrow(openalex),
    nrow(cochrane),
    nrow(pubmed) + nrow(openalex) + nrow(cochrane),
    nrow(combined),
    nrow(deduplicated),
    sum(
      screening_data$potential_relevance,
      na.rm = TRUE
    ),
    sum(!is.na(deduplicated$PY))
  )
  
)

openxlsx::write.xlsx(
  final_report,
  "Results/Reports/Final_Analysis_Report.xlsx",
  overwrite = TRUE
)


############################################################
# STEP 31: SAVE FINAL OBJECTS
############################################################

saveRDS(
  M_pubmed,
  "Data/Processed/PubMed_Converted_Bibliometrix.rds"
)

saveRDS(
  deduplicated,
  "Data/Processed/Final_Combined_Dataset.rds"
)

saveRDS(
  pubmed_results,
  "Results/Reports/PubMed_Bibliometric_Results.rds"
)


############################################################
# STEP 32: COMPLETION MESSAGE
############################################################

cat("\n")
cat("============================================\n")
cat("BIBLIOMETRIC ANALYSIS COMPLETED\n")
cat("============================================\n")

cat(
  "\nPubMed records:",
  nrow(pubmed),
  "\n"
)

cat(
  "OpenAlex records:",
  nrow(openalex),
  "\n"
)

cat(
  "Cochrane records:",
  nrow(cochrane),
  "\n"
)

cat(
  "Final combined records:",
  nrow(deduplicated),
  "\n"
)

cat(
  "Potentially relevant records:",
  sum(
    screening_data$potential_relevance,
    na.rm = TRUE
  ),
  "\n"
)

cat("\nCheck these output folders:\n")

cat("Data/Processed\n")
cat("Results/Tables\n")
cat("Results/Plots\n")
cat("Results/Reports\n")

cat("\nScript finished.\n")



############################################################
# OPTIONAL: BIBLIOSHINY
############################################################

# Run separately in the RStudio Console:
#
bibliometrix::biblioshiny()
#
# Import a properly converted database export through
# the Biblioshiny interface.
############################################################
