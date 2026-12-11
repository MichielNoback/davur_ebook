## Download current FASTA headers for the regex exercise "Fasta Headers" (ch. 18/19).
## The file mixes the two header styles students meet today:
##   UniProt:      >sp|P49789|FHIT_HUMAN Bis(5'-adenosyl)-triphosphatase OS=Homo sapiens OX=9606 GN=FHIT PE=1 SV=3
##   NCBI RefSeq:  >NP_002003.1 bis(5'-adenosyl)-triphosphatase [Homo sapiens]
## Run from the project root: Rscript data-raw/fasta_headers.R
##
## Writes data/fasta_headers.txt (headers only, no sequences).

## Hard-coded on purpose: these fix the published file; change only deliberately and rerun.
UNIPROT_QUERIES <- c(
    "gene_exact:FHIT AND reviewed:true",                              # FHIT in animals (Swiss-Prot, sp|)
    "gene_exact:hinT AND taxonomy_id:2 AND reviewed:true",                       # bacterial HinT; OS names carry strains
    "protein_name:\"HIT family protein\" AND taxonomy_id:816 AND reviewed:false")  # Bacteroides (TrEMBL, tr|)
UNIPROT_N <- c(5, 3, 2)
NCBI_ORGANISMS <- c("Canis lupus familiaris", "Gallus gallus", "Danio rerio", "Ovis aries", "Sus scrofa")
NCBI_TERM <- sprintf("FHIT[gene] AND refseq[filter] AND (%s)",
                     paste0("\"", NCBI_ORGANISMS, "\"[orgn]", collapse = " OR "))
NCBI_N    <- length(NCBI_ORGANISMS)   # one header per organism

message("Run on ", Sys.Date())
options(timeout = 120)

uniprot <- unlist(Map(function(q, n) {
    url <- sprintf("https://rest.uniprot.org/uniprotkb/search?query=%s&format=fasta&size=%d",
                   URLencode(q, reserved = TRUE), n)
    grep("^>", readLines(url, warn = FALSE), value = TRUE)
}, UNIPROT_QUERIES, UNIPROT_N), use.names = FALSE)

eutils <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils"
ids <- jsonlite::fromJSON(sprintf("%s/esearch.fcgi?db=protein&retmode=json&retmax=100&term=%s",
                                  eutils, URLencode(NCBI_TERM, reserved = TRUE)))$esearchresult$idlist
ncbi <- grep("^>", readLines(sprintf("%s/efetch.fcgi?db=protein&rettype=fasta&id=%s",
                                     eutils, paste(ids, collapse = ",")), warn = FALSE), value = TRUE)
## one header per organism, preferring curated NP_ records over predicted XP_ ones
ncbi <- ncbi[order(!grepl("^>NP_", ncbi), ncbi)]
ncbi <- ncbi[!duplicated(sub(".*\\[(.+)\\]$", "\\1", ncbi))]
ncbi <- ncbi[order(match(sub(".*\\[(.+)\\]$", "\\1", ncbi), NCBI_ORGANISMS))]

headers <- c(uniprot, ncbi)
stopifnot(length(headers) == sum(UNIPROT_N) + NCBI_N)
writeLines(headers, "data/fasta_headers.txt")
message("fasta_headers.txt: ", length(uniprot), " UniProt + ", length(ncbi), " NCBI headers")
