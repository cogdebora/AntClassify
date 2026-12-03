\name{ant_community}
\alias{ant_community}
\docType{data}
\title{Atlantic Forest ant community dataset}
\description{
  A real ant community dataset extracted from ATLANTIC ANTS,
  a compilation of ant records from the Atlantic Forest of
  South America. The dataset contains abundance values for
  33 taxa recorded at three localities in primary forest
  in Parque Estadual do Rio Doce, Minas Gerais, Brazil.
}
\usage{data(ant_community)}
\format{
  A data frame with 3 rows and 33 columns. Rows represent
  sampling localities and columns represent ant taxa.
  Row names identify the localities (TT1C, TT2S, and TT3S).
  All columns contain numeric abundance values. Taxon names
  follow the labels provided in the ATLANTIC ANTS dataset.
}
\details{
  The dataset is a subset of the ATLANTIC ANTS database
  (Silva et al., 2022), based on the original study by
  Coelho and Ribeiro (2006) in Parque Estadual do Rio Doce,
  Minas Gerais, Brazil.

  The subset includes records assigned to primary forest
  habitats from three localities: TT1C, TT2S, and TT3S.
  Records marked for exclusion in the source database
  (Exclude = 1) were not included. Abundance values were
  aggregated by locality and taxon using the
  Total.Ant.Abundance field.

  The resulting matrix contains 33 taxa and a total sum
  of 287 abundance units across the three localities.
  The locality totals are 35 for TT1C, 52 for TT2S,
  and 200 for TT3S.

  This dataset is intended as a real-data example for
  demonstrating the AntClassify workflow. The summed
  abundance values should be interpreted according to
  the measurement definitions in the original database.
}
\source{
  Silva et al. (2022), ATLANTIC ANTS dataset, Data S1.
  Original records from Coelho and Ribeiro (2006).
}
\references{
  Coelho, I. R. and Ribeiro, S. P. (2006). Environment
  heterogeneity and seasonal effects in ground-dwelling
  ant (Hymenoptera: Formicidae) assemblages in the Parque
  Estadual do Rio Doce, MG, Brazil. Neotropical
  Entomology, 35(1), 19-29.
  \doi{10.1590/S1519-566X2006000100004}

  Silva, R. R., Martello, F., Feitosa, R. M., et al.
  (2022). ATLANTIC ANTS: a data set of ants in Atlantic
  Forests of South America. Ecology, 103(2), e03580.
  \doi{10.1002/ecy.3580}
}
\examples{
data(ant_community)
dim(ant_community)
rowSums(ant_community)
sum(ant_community)
}
\keyword{datasets}
