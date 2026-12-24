#' Sapid Package Datasets
#'
#' This page documents the built-in datasets in the `sapid` package,
#' which provide sensory panel data, sample metadata, and reference
#' dictionaries for taste-characterization workflows.
#' All datasets originate from or are derived from the *Swertia chirayita*
#' case study published in \doi{10.1016/j.crfs.2025.101043},
#' with these processed tables archived at
#' <https://zenodo.org/records/14616396>. The raw NMR spectra are at
#' <https://zenodo.org/records/14414272> and the raw LC-MS/CAD files in MassIVE
#' (`MSV000096654`); the raw spreadsheets are not distributed.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_0154 Small molecules
#' @concept EDAM:topic_0780 Plant biology
#' @concept EDAM:data_2048 Report
#' @format NULL
#' @name sapid-data
NULL

#' Chasselas Sensory Panel Taste Ratings
#'
#' Ratings of the same Chasselas wine tasted blind at the beginning and at the
#' end of each session, before and after the fractions of that session. The
#' fractions were not added to the wine.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:data_2048 Report
#' @format A data frame with 1,314 rows and 6 columns:
#' \describe{
#'   \item{date}{ISO 8601 timestamp of the rating session}
#'   \item{jury}{Juror identifier (e.g., `"jury_01"`)}
#'   \item{product}{Product identifier
#'     (`"product_1before"`, `"product_2after"`), relative to the tasting of
#'     the fractions}
#'   \item{session}{Session identifier (e.g., `"session_06"`)}
#'   \item{taste}{Taste attribute or descriptor
#'     (e.g., `"sourness"`, `"bitterness"`)}
#'   \item{value}{Numerical rating value for the attribute}
#' }
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(chasselas)
#' head(chasselas)
#' table(chasselas$taste)
"chasselas"

#' 3-AFC Threshold Test and Intensity Ratings of the Raw Extract
#'
#' 3-alternative forced choice (3-AFC) detection test over an ascending
#' concentration series of the raw extract, with juror intensity ratings and
#' free descriptors at each concentration. AFC counts are panel totals per
#' concentration and are repeated on every juror row of that concentration.
#'
#' @details
#' The extract tasted is the ethanolic fraction of the vacuum liquid
#' chromatography (`V_03` in [fractions]), from which the fractions `M_01` to
#' `M_82` were made, not the crude extract.
#'
#' There is one row per free descriptor: a juror who gave several descriptors
#' at a concentration has the same `value` on each row. Only jurors whose 3-AFC
#' answer was correct have rows, so the number of jurors at a concentration
#' equals `afc_correct` (5 of 12 at 0.01 mg/L). Near and below the threshold
#' most correct answers are guesses, and the intensities of the other jurors
#' are not in the table.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:topic_2269 Statistics and probability
#' @concept EDAM:data_2048 Report
#' @format A data frame with 76 rows and 6 columns:
#' \describe{
#'   \item{concentration}{Raw extract concentration in mg/L}
#'   \item{jury}{Juror identifier (e.g., `"jury_01"`)}
#'   \item{taste}{Free descriptor given by the juror, in French
#'     (e.g., `"amer"`, `"acide"`)}
#'   \item{value}{Intensity rating on the 0--10 scale}
#'   \item{afc_correct}{Panel count of correct 3-AFC responses at this
#'     concentration}
#'   \item{afc_total}{Panel count of 3-AFC responses at this concentration}
#' }
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(concentration_afc)
#' head(concentration_afc)
#' summary(concentration_afc)
"concentration_afc"

#' Sensory Profiles with Harmonized Taste Descriptors
#'
#' The primary sensory panel dataset containing taste profile ratings
#' for *Swertia chirayita* sample fractions. Includes original (as entered
#' by panelists) and harmonized (standardized) taste descriptor terms.
#' This is the main table for sensory-MS correlation analyses.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:data_2048 Report
#' @format A data frame with 1,665 rows and 6 columns:
#' \describe{
#'   \item{fraction}{Fraction identifier (e.g., `"fraction_17"`)}
#'   \item{session}{Session identifier (e.g., `"session_01"`)}
#'   \item{jury}{Juror identifier (e.g., `"jury_03"`)}
#'   \item{taste_original}{Original taste descriptor as entered by panelist}
#'   \item{taste_harmonized}{Standardized/harmonized taste descriptor}
#'   \item{value}{Intensity rating on the 0--10 scale}
#' }
#'
#' @details
#' `session_<k>` labels the tasting session of fraction cluster `k`
#' (`session_01` = fractions 17--21, ..., `session_07` = fractions 64--71),
#' not the chronological order; see [get_session_info()].
#'
#' Fractions were not tasted at one concentration. Each was presented at 3 mg/L
#' multiplied by its mass share of the fractionated extract, then diluted 50
#' times in `session_03` and concentrated 2 times in `session_07` (section
#' 4.4.4 of the article). Ratings therefore already depend on the mass of the
#' fraction, they are not corrected for the dilution, and they are not directly
#' comparable between these sessions and the others.
#'
#' Missing or empty harmonized values indicate descriptors that could not
#' be consistently mapped across panelists or were deemed non-informative
#' (e.g., `"RIEN"` meaning `"nothing"`).
#' Use `!is.na(taste_harmonized) & taste_harmonized != ""` to filter
#' for valid descriptors in analyses.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(profiles)
#' head(profiles)
#' table(profiles$taste_harmonized)[table(profiles$taste_harmonized) > 10]
"profiles"

#' Napping Session Coordinates
#'
#' Coordinates assigned to sample fractions during napping sessions,
#' recorded by individual jurors (panelists). Each juror positioned samples
#' on a 2D plane; coordinates represent their sensory perception of similarity.
#'
#' @concept EDAM:topic_2269 Statistics and probability
#' @concept EDAM:data_2048 Report
#' @format A data frame with 64 rows and 30 columns:
#' \describe{
#'   \item{fraction}{Fraction number as character (e.g., `"17"`)}
#'   \item{session}{Session identifier (e.g., `"session_01"`); see
#'     [profiles]}
#'   \item{J01X, J01Y, J02X, J02Y, J03X, J03Y, J04X, J04Y, J05X, J05Y, J06X,
#'     J06Y, J07X, J07Y, J08X, J08Y, J09X, J09Y, J10X, J10Y, J11X, J11Y, J12X,
#'     J12Y, J13X, J13Y, J14X, J14Y}{Napping coordinates for each juror;
#'     column pairs (`JxxX`, `JxxY`) represent X and Y positions assigned by
#'     juror `Jxx`}
#' }
#'
#' @details
#' Napping is a projective sensory method where panelists position samples
#' on a 2D plane based on perceived similarity. This produces a sensory map
#' that can be analyzed via correspondence analysis or PCA.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(napping_coordinates)
#' head(napping_coordinates)
#' colnames(napping_coordinates)
"napping_coordinates"

#' Napping Session Descriptors
#'
#' Taste descriptors and attributes assigned to sample fractions
#' during napping sessions. Each descriptor was provided by a juror
#' for a specific fraction, with original, intermediate, and harmonized forms.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:data_2048 Report
#' @format A data frame with 1,146 rows and 6 columns:
#' \describe{
#'   \item{fraction}{Fraction identifier (e.g., `"fraction_17"`)}
#'   \item{session}{Session identifier (e.g., `"session_01"`)}
#'   \item{jury}{Juror identifier (e.g., `"J1"`)}
#'   \item{taste_original}{Original descriptor as written by juror}
#'   \item{taste_intermediate}{Intermediate standardization step}
#'   \item{taste_harmonized}{Final harmonized descriptor}
#' }
#'
#' @details
#' Napping descriptors complement napping coordinates. While coordinates
#' represent spatial positioning of similarities, descriptors provide
#' explicit sensory attribute labels that jurors associate with each sample.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(napping_descriptors)
#' head(napping_descriptors)
#' unique(napping_descriptors$taste_harmonized)
"napping_descriptors"

#' Swertia chirayita Sample Fractionation Hierarchy
#'
#' Hierarchical record of sample preparation and fractionation of
#' *Swertia chirayita*, documenting parent-child relationships and mass
#' (in milligrams) at each step. Useful for tracking sample lineage
#' and mass balance through extraction and purification.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:data_2048 Report
#' @format A data frame with 94 rows and 3 columns:
#' \describe{
#'   \item{parent}{Parent fraction identifier (`NA` for root material)}
#'   \item{label}{Child fraction or processing step identifier}
#'   \item{mass}{Mass in milligrams at this stage}
#' }
#'
#' @details
#' The hierarchy starts with raw plant material and initial solvents
#' (EtOH, water) and traces through extraction, decanting, drying, and
#' sub-fractionation steps (`V_01` to `V_04`) leading to the fractions
#' `M_01` to `M_82`.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(fractions)
#' head(fractions)
#' subset(fractions, !is.na(parent))
"fractions"

#' NMR Cluster Assignments of Fractions
#'
#' Published cluster of each fraction (Ward linkage on
#' square-root-transformed 1H NMR peak areas, `k = 7`). The cluster is
#' encoded by its plot color.
#'
#' @concept EDAM:operation_3432 Clustering
#' @concept EDAM:data_2048 Report
#' @format A data frame with 54 rows and 2 columns:
#' \describe{
#'   \item{group}{Cluster color (e.g., `"#e31a1c"`)}
#'   \item{rowname}{Fraction number (e.g., `17`)}
#' }
#'
#' @details
#' Used by [plot_chromatograms()] to color fractions. These are the clusters of
#' the article, on which the tasting sessions were based; [cluster_nmr()] does
#' not return the same clusters on the public spectra, with its defaults or
#' with Canberra distance.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(groups)
#' head(groups)
#' unique(groups$group)
"groups"

#' Generic Taste Terms Dictionary
#'
#' A reference dictionary for mapping taste descriptors to standardized
#' terms. Includes original, translated, and simplified versions.
#' Designed for generic/widely-used sensory attributes.
#'
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @format A data frame with 64 rows and 3 columns:
#' \describe{
#'   \item{original}{Original or raw descriptor (often in French)}
#'   \item{translated}{English translation}
#'   \item{translated_simple}{Simplified/harmonized English form}
#' }
#'
#' @details
#' Used by data harmonization functions (e.g., [harmonize_terms()])
#' to standardize taste terminology across panelists and sessions.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(dictionary_generic)
#' head(dictionary_generic)
#' subset(dictionary_generic, original == "BOIS\u00c9")
"dictionary_generic"

#' Napping-Specific Taste Terms Dictionary
#'
#' A reference dictionary specifically for napping session terminology,
#' mapping napping-specific descriptors to standardized terms.
#'
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @format A data frame with 45 rows and 2 columns:
#' \describe{
#'   \item{original}{Original napping descriptor}
#'   \item{translated}{Standardized descriptor}
#' }
#'
#' @details
#' Napping methods often generate unique terminology or abbreviations
#' (e.g., `"_LEGER"` for `"light"`). This dictionary maps these to
#' harmonized forms used in broader analyses.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(dictionary_napping)
#' head(dictionary_napping)
#' subset(dictionary_napping, grepl("LEGER", original))
"dictionary_napping"

#' Specific Taste Terms Dictionary
#'
#' A reference dictionary for specific or less-common taste descriptors,
#' including mappings to English translations and simplified forms.
#'
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @format A data frame with 196 rows and 3 columns:
#' \describe{
#'   \item{original}{Original specific descriptor (often in French)}
#'   \item{translated}{English translation}
#'   \item{translated_simple}{Simplified/harmonized English form}
#' }
#'
#' @details
#' Larger and more specialized than [dictionary_generic].
#' Used for full harmonization of all descriptors in the dataset.
#'
#' @source \doi{10.1016/j.crfs.2025.101043};
#'   Zenodo \url{https://zenodo.org/records/14616396}
#'
#' @examples
#' data(dictionary_specific)
#' head(dictionary_specific)
#' nrow(dictionary_specific)
"dictionary_specific"
