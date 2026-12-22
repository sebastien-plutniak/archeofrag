\name{PontDeLaMouline}
\docType{data}

\alias{PontDeLaMouline}
\alias{pontDeLaMouline.connection}
\alias{pontDeLaMouline.fragments}

\title{Dataset: Refitting relationships between  lithic fragments from the Pont de la Mouline site, Palaeolithic and Neolithic levels}
\description{
Pont de la Mouline is an open-air site in Bergerac, France. This dataset describes the refitting 'connection' relationships between lithic fragments found during the excavation of the Palaeolithic and Neolithic/Protohistoric levels directed in 2012 by Céline Lagarde-Cardona. Connection relationship refers to physical connection between two fragments that were part of the same object. 
    
    The dataset includes two tables:
    \itemize{
        \item\code{pontDeLaMouline.connection}: connection relationships between fragments.
        \item\code{pontDeLaMouline.fragments}: information about the fragments.
    }
    Metadata are accessible through the \code{comment()} function.
}
\usage{data(PontDeLaMouline)}
\format{
    \itemize{
        \item\code{pontDeLaMouline.connection} is a 315x2 matrix. Each line describes a connection relationship between two fragments. Their unique identifiers are given in column 'id1' and in column 'id2', respectively. 
        \item\code{pontDeLaMouline.fragments} is a 392x13 data frame:
        \itemize{
            \item id: fragment unique identifier 
            \item layer: archaeological layer where the fragment was found
            \item layer_geology: geological layer where the fragment was found
            \item occupation: chronological period attributed to the layer where the fragment was found
            \item x: x coordinate of the location where the fragment was found (in centimetre)
            \item y: y coordinate of the location where the fragment was found (in centimetre)
            \item z: z coordinate of the location where the fragment was found (in centimetre)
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
	  	\item Michel A. 2026. 'Archaeological data from the Pont de la Mouline Palaeolithic-Neolithic site (Bergerac, France)'. Zenodo. https://doi.org/10.5281/zenodo.25503203
	  	\item  Lagarde-Cardona C., J.-P. Chadelle. 2016. 'Bergerac – Pont de la Mouline', ADLFI. Archéologie de la France, https://doi.org/10.4000/adlfi.16294
	  	\item Lagarde-Cardona C. 2018. Pont de la Mouline. Bergerac, Dordogne, Nouvelle-Aquitaine. Rapport final d'opération archéologique. Périgueux: Conseil départemental de la Dordogn, Service d'archéologie.
        }
    }
\keyword{datasets}

\examples{
data(PontDeLaMouline)
head(pontDeLaMouline.fragments)
comment(pontDeLaMouline.fragments)
}


