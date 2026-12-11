#' Convert ORCID identifiers to author names
#'
#' Converts ORCID identifiers (for example
#' \code{"https://orcid.org/0000-0003-1159-3991"}) to author names such as
#' \code{"Boeschen, Ingmar"}. Entries that already contain a name and no
#' identifier are returned unchanged.
#'
#' By default the function first looks the identifiers up in the self-curated
#' data set \code{\link{ORCiD}} that ships with the package. Identifiers that
#' are not found there can optionally be resolved through the public ORCID API.
#' Querying the API requires the \pkg{rorcid} package and a valid ORCID token
#' (see \code{rorcid::orcid_auth()}); without a token only the local data set
#' is used.
#'
#' @param x A vector of ORCID identifiers and/or author names.
#' @param useDB Logical. If \code{TRUE} (default), the bundled
#'   \code{\link{ORCiD}} data set is consulted first.
#' @param api Logical. If \code{TRUE} (default), identifiers not found in the
#'   data set are looked up via the ORCID API. Set to \code{FALSE} to work
#'   completely offline.
#'
#' @return A character vector with the converted entries in the same order as
#'   \code{x}.
#'
#' @export
#' @examples
#' \dontrun{
#' # Uses the ORCID API and therefore needs a token
#' orcid2name(c("https://orcid.org/0000-0003-1159-3991",
#'              "Einstein, Albert"))
#'
#' # Work offline with the bundled data set only
#' orcid2name("https://orcid.org/0000-0003-1159-3991", api = FALSE)
#' }

#library(rorcid)
orcid2name<-function(x,useDB=TRUE,api=TRUE){
  x<-unlist(x)
  # correct some errors in ORCID-address
  x<-gsub("/$|;$","",x)
  x<-gsub("//","/",x)
  x<-gsub("rcid  *\\. *org|rcid *\\.  *org","rcid.org",x)
  
  if(useDB==TRUE){
  x<-ORCID2nameDB(x) # function definition on bottom of script
  }
  
## if still has ID or useDB==FALSE, convert with ORCID API
  if(api==TRUE){
  # get index
  index<-grep("[0-9a-zA-Z]{4}-[0-9a-zA-Z]{4}-[0-9a-zA-Z]{4}-[0-9a-zA-Z]{4}",x)
  if(length(index)>0){
  x<-gsub(".*([0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9A-Z]{4}).*","\\1",x)
    for(i in 1:length(index)){
      tryCatch({
        o<-rorcid::orcid_id(orcid=x[index[i]])
        n<-o[[1]]["name"]
        given<-unname(unlist(n[[1]]["given-names"]))
        family<-unname(unlist(n[[1]]["family-name"]))
        out<-(paste0(family,", ",given))
        x[index[i]]<-out
      },error=function(e) x[index[i]])
    }}
  }
  return(x)
}


ORCID2nameDB<-function(x){
  x<-gsub(".*([0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9A-Z]{4}).*","\\1",x)
  output<-x
  # which have ORCiD
  hasORCiD<-grep("[0-9a-zA-Z]{4}-[0-9a-zA-Z]{4}-[0-9a-zA-Z]{4}-[0-9a-zA-Z]{4}",output)
  # if has ORCID
  if(length(hasORCiD)>0){
    
    # ORCiDs in input that are present in data base
    j<-which(is.element(gsub(".*rcid\\. *org/","",output[hasORCiD]),graphing::ORCiD$ID))
    if(length(j)>0){
      # Index of these ORCIDS
      for(k in j) output[hasORCiD][k]<-graphing::ORCiD$Author[grep(gsub(".*rcid\\. *org/","",output[hasORCiD][k]),graphing::ORCiD$ID,fixed=TRUE)]
      #        i<-grep(paste0(gsub(".*rcid\\.org/","",output[j]),collapse="|"),ORCiD$ID,fixed=F)
      # replace ORCID with name
      #        if(length(i)>0) output[j]<-ORCiD$Author[i]
    }
  }
  return(output)
}
