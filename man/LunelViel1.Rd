\name{LunelViel1}
\docType{data}

\alias{LunelViel1}
\alias{lunelviel1.connection}
\alias{lunelviel1.fragments}

\title{Dataset: Refitting relationships between bone and lithic fragments from the Lunel-Viel 1 site, Palaeolithic levels}
\description{
Lunel Viel 1 is a cave located in Lunel Viel, France. This dataset describes the refitting 'connection' relationships between bone and lithic fragments found during the excavation of the Middle Pleistocene levels led by Eugene Bonifay from 1962 to 1982. Connection relationship refers to physical connection between two fragments that were part of the same object. 
    
    The dataset includes two tables:
    \itemize{
        \item\code{lunelviel1.connection}: connection relationships between fragments.
        \item\code{lunelviel1.fragments}: information about the fragments.
    }
    Metadata are accessible through the \code{comment()} function.
}
\usage{data(LunelViel1)}
\format{
    \itemize{
        \item\code{lunelviel1.connection} is a 275x2 matrix. Each line describes a connection relationship between two fragments. Their unique identifiers are given in column 'id1' and in column 'id2', respectively. 
        \item\code{lunelviel1.fragments} is a 462x6 data frame:
        \itemize{
            \item id: fragment unique identifier 
            \item layer: archaeological layer where the fragment was found
            \item object_type: ype of matral (bone or lithic)
            \item x: x coordinate of the location where the  fragment was found (in centimetre)
            \item y: y coordinate of the location where the  fragment was found (in centimetre)
            \item z: z coordinate of the location where the  fragment was found (in centimetre)
        }
    }
}
\details{
Refits were recorded by set of refitting fragments (and not by pair). Consequently, for the sets including more than two fragments, it is impossible to determine the exact distribution of the refitting relationships (if fragment A refits with fragments B and C, whether fragments B and C also refits together). So, in this dataset, the refits for those sets are parsimoniously modeled as chains (by consequence, the number of relationships might be underestimated).  
}

\references{
    \itemize{
	  	\item Brugal J.-P.,  C. Giuliani, C. Mathias, C. 2026. Lunel-Viel 1 (LV1) bone and lithic refits (Version 1), Nakala. https://doi.org/10.34847/NKL.B0866P8X
	  	\item Giuliani C., C. Mathias, C. Viallet,  M. Araujo-Igreja,  M. E. Coustures, J.-P. Brugal, J. P. 2026. Beyond layers: Integrating lithic and faunal refitting to reassess site formation processes at Lunel-Viel I (Middle Pleistocene, France). Journal of Archaeological Science: Reports, 77, https://doi.org/10.1016/j.jasrep.2026.106223.
        }
    }
\keyword{datasets}

\examples{
data(LunelViel1)
head(lunelviel1.fragments)
comment(lunelviel1.fragments)
}


