\name{ArenalDeLaVirgen4}
\docType{data}

\alias{ArenalDeLaVirgen4}
\alias{arenalDeLaVirgen4.connection}
\alias{arenalDeLaVirgen4.fragments}

\title{Dataset: Refitting relationships between lithic fragments from the Arenal de la Virgen site}
\description{
   The  Arenal de la Virgen is a cave located in Alicante, Spain.  This dataset describes the refitting 'connection' relationships between lithic fragments found in layer IV, attributed to the Mesolithic period. The material is associated to a single spatial unit. Connection relationship refers to physical connection between two fragments that were part of the same object. Three types of relationships are distinguished:
    \itemize{
        \item refit: connections derived from intentional conchoidal fracture
        \item conjoin: connections derived from unintentional non-conchoidal fractures
        \item thermal conjoin: connections derived from thermal alteration
    }
    
   
   
  The dataset is composed of two tables:
    \itemize{
        \item\code{arenalDeLaVirgen4.connection}: connection relationships between fragments.
        \item\code{arenalDeLaVirgen4.fragments}: information about the fragments.
    }
    Metadata are accessible through the \code{comment()} function.
}

\usage{data(ArenalDeLaVirgen4)}

\format{
    \itemize{
        \item\code{ArenalDeLaVirgen4.connection} is a 56x3 data frame. Each line describes a connection relationship between two fragments. 
        \itemize{
            \item id1: for the considered connction rlatnionship, unique identifier of the first fragment
            \item id2: for the considered connction rlatnionship, unique identifier of the second fragment 
            \item type: type of the refitting connection
        }
        \item\code{ArenalDeLaVirgen4.fragments} is a 84x9 data frame:
        \itemize{
            \item id: fragment unique identifier 
            \item category: lithic remain type
            \item x: x coordinates of the excavation grid square where the fragments were found (in centimetre)
            \item y: y coordinates of the excavation grid square where the fragments were found (in centimetre)
            \item z: z coordinates of the excavation grid square where the fragments were found (in centimetre)
            \item volume: estimated volume of the fragment (in cubic centimetre)
            \item length: width of the fragment (in millimetre)
            \item width: width of the fragment (in millimetre)
            \item thickness: thickness of the fragment (in millimetre)
            \item weight: weight of the fragment (in gram)
        }
    }
    
}
\references{
    \itemize{
       \item Rabunal, J. R., M. Gomez-Puche,  A. Polo-Díaz, J. Fernandez-Lopez de Pablo, J. 2022. 'PALEODEM/ Supplementary materials of the manuscript "Unraveling Early Holocene occupation patterns at El Arenal de la Virgen (Alicante, Spain) open-air site: an integrated palimpsest analysis'. Zenodo. https://doi.org/10.5281/zenodo.6656480      
      \item  Rabunal J. R., M. Gomez‑Puche, A. Polo‑Diaz, J. Fernandez‑Lopez de Pablo. 2023. 'Unraveling Early Holocene occupation patterns at El Arenal de la Virgen (Alicante, Spain) open‑air site: an integrated palimpsest analysis', Archaeological and Anthropological Sciences, 15, https://doi.org/10.1007/s12520-023-01805-5
   }
}
\keyword{datasets}

\examples{
data(ArenalDeLaVirgen4)
head(arenalDeLaVirgen4.fragments)
comment(arenalDeLaVirgen4.fragments)
}

