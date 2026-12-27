#' Related publications by the author
#'
#' Peer-reviewed work by the author of the package and co-authors, on remittances, digital payments,
#' financial inclusion, entrepreneurial finance, open data and artificial intelligence. It is background to
#' the package. None of it describes the models here: for those, cite the sources that the reports name.
#'
#' * Niankara, I., Aljallad, Y., Soussi, O., Maghrabi, K., Alkhyeli, M. and Alghool, S. (2025).
#'   The Impact of Artificial Intelligence on Fresh Graduate Labor Demand: A Theoretical and
#'   Empirical Analysis with Industry and Firm Heterogeneity. *2025 Global Congress on Emerging
#'   Technologies (GCET)*, 181-190, IEEE. \doi{10.1109/GCET68529.2025.11450624}
#' * Niankara, I. and Gnegne, Y. (2025). Mapping the Intellectual Structure and Emerging Trends
#'   in Artificial Intelligence Applications to Social Network Analysis: A Bibliometric and
#'   Network Perspective (2010-2024). *2025 12th International Conference on Social Networks
#'   Analysis, Management and Security (SNAMS)*, 124-131, IEEE.
#'   \doi{10.1109/SNAMS67467.2025.11391230}
#' * Niankara, I. (2024). Evaluating the influence of digital strategy on the interplay between
#'   quality certification and sales performance using data science and machine learning
#'   algorithms. *Journal of Open Innovation: Technology, Market, and Complexity*, 10(3), 100354.
#'   \doi{10.1016/j.joitmc.2024.100354}
#' * Niankara, I. (2023). The impact of financial inclusion on digital payment solution uptake
#'   within the Gulf Cooperation Council Economies. *International Journal of Innovation
#'   Studies*, 7(1), 1-17. \doi{10.1016/j.ijis.2022.09.004}
#' * Niankara, I. and Traoret, R. I. (2023). Towards an encompassing concept of remittance in
#'   the digital era: Assessing the role of formal banking and mobile money accounting in its
#'   spatial flow. *Journal of Open Innovation: Technology, Market, and Complexity*, 9(3),
#'   100107. \doi{10.1016/j.joitmc.2023.100107}
#' * Niankara, I. (2022). Sustainability through open data sharing and reuse in the Digital
#'   Economy. *2022 International Arab Conference on Information Technology (ACIT)*, 1-11, IEEE.
#'   \doi{10.1109/ACIT57182.2022.9994191}
#' * Niankara, I. (2022). Empirical Analysis of the Global Supply and Demand of Entrepreneurial
#'   Finance: A Random Utility Theory Perspective. *Journal of Open Innovation: Technology,
#'   Market, and Complexity*, 8(1), 26. \doi{10.3390/joitmc8010026}
#' * Niankara, I. (2022). Government and private sectors' electronic transfer practices and
#'   financial inclusion in the economic community of the West African States. *International
#'   Journal of Finance & Economics*, 27(4), 4018-4047. \doi{10.1002/ijfe.2357}
#' @return A table with one row for each publication: `authors`, `title`, `published_in`, `details` and `doi`
#' @export
#' @examples
#' related_publications()$doi
related_publications <- function() {
  one <- function(...) data.frame(authors = ..1, title = ..2, published_in = ..3, details = ..4, doi = ..5)
  rbind(
    one("Niankara, I., Aljallad, Y., Soussi, O., Maghrabi, K., Alkhyeli, M. and Alghool, S. (2025)",
        "The Impact of Artificial Intelligence on Fresh Graduate Labor Demand: A Theoretical and Empirical Analysis with Industry and Firm Heterogeneity",
        "2025 Global Congress on Emerging Technologies (GCET)", "181-190, IEEE", "10.1109/GCET68529.2025.11450624"),
    one("Niankara, I. and Gnegne, Y. (2025)",
        "Mapping the Intellectual Structure and Emerging Trends in Artificial Intelligence Applications to Social Network Analysis: A Bibliometric and Network Perspective (2010-2024)",
        "2025 12th International Conference on Social Networks Analysis, Management and Security (SNAMS)", "124-131, IEEE", "10.1109/SNAMS67467.2025.11391230"),
    one("Niankara, I. (2024)",
        "Evaluating the influence of digital strategy on the interplay between quality certification and sales performance using data science and machine learning algorithms",
        "Journal of Open Innovation: Technology, Market, and Complexity", "10(3), 100354", "10.1016/j.joitmc.2024.100354"),
    one("Niankara, I. (2023)",
        "The impact of financial inclusion on digital payment solution uptake within the Gulf Cooperation Council Economies",
        "International Journal of Innovation Studies", "7(1), 1-17", "10.1016/j.ijis.2022.09.004"),
    one("Niankara, I. and Traoret, R. I. (2023)",
        "Towards an encompassing concept of remittance in the digital era: Assessing the role of formal banking and mobile money accounting in its spatial flow",
        "Journal of Open Innovation: Technology, Market, and Complexity", "9(3), 100107", "10.1016/j.joitmc.2023.100107"),
    one("Niankara, I. (2022)",
        "Sustainability through open data sharing and reuse in the Digital Economy",
        "2022 International Arab Conference on Information Technology (ACIT)", "1-11, IEEE", "10.1109/ACIT57182.2022.9994191"),
    one("Niankara, I. (2022)",
        "Empirical Analysis of the Global Supply and Demand of Entrepreneurial Finance: A Random Utility Theory Perspective",
        "Journal of Open Innovation: Technology, Market, and Complexity", "8(1), 26", "10.3390/joitmc8010026"),
    one("Niankara, I. (2022)",
        "Government and private sectors' electronic transfer practices and financial inclusion in the economic community of the West African States",
        "International Journal of Finance & Economics", "27(4), 4018-4047", "10.1002/ijfe.2357"))
}
