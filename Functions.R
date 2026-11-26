##########
#Pipeline#
##########

#Fasta(Organizm_cds/ml, wczytywana fasta) -> set.seed -> Fifty(Organizm_cds/ml) -> ET(Organizm_cds/ml_cp/ml) -> Lista(Organizm) -> Tabela(Organizm)
#Przykład:
#Fasta(Danio_cds, "Danio_rerio.GRCz11.cds.all.fa.gz) -> set.seed(123) -> Fifty(Danio_cds) -> ET(Danio_cds_cp) ->Lista(Danio) -> Tabela(Danio)
##################
#Wczytanie paczek#
#Wczytanie plików#
##################
library(Biostrings)
library(dplyr)

#Funkcja: wczytaj pliki fasta

Fasta <- function(obiekt, plik) {
  assign(deparse(substitute(obiekt)),
  readDNAStringSet(plik),
  envir = .GlobalEnv)
}


###############
#Podzial 50/50#
###############
set.seed(123)

#Funkcja: podziel na dwie równe części, losowo dla _cp oraz _ml

Fifty <- function(Fasta) {
  nazwa_cp <- paste(deparse(substitute(Fasta)), "cp", sep = "_") #substitute - pobiera nazwę z Fasta, deparse zamienia na nazwę (""), paste wkleja
  n <- sample(length(Fasta))
  cp <- Fasta[n[1:(length(n)/2)]]
  assign(nazwa_cp, cp, envir = .GlobalEnv)
  nazwa_ml <- paste(deparse(substitute(Fasta)), "ml", sep = "_")
  ml <- Fasta[n[-(1:(length(n)/2))]]
  assign(nazwa_ml, ml, envir = .GlobalEnv)
  stopifnot(intersect(names(cp), names(ml)) == 0 ) #zatrzymaj sie, jesli wartosci pojawiajace sie w nazwach tu i tu (intersect) nie sa rowne 0
  rm(list = deparse(substitute(Fasta)), envir = .GlobalEnv)
}

#Funkcja: sprawdź, czy nazwy pozycji się powtarzają w obu zbiorach

Nazwy <- function(Fasta_cp, Fasta_ml) {
  any(names(Fasta_cp) %in% names(Fasta_ml))
}

###############
#Podzial 80/20#
###############
set.seed(456)

#Funkcja: podzial cp oraz ml dla cds oraz ncrna losowo na 80 oraz 20%

ET <- function(Fasta) {
  n <- sample(length(Fasta))
  nazwa_tr <- paste(deparse(substitute(Fasta)), "tr", sep = "_")
  tr <- Fasta[n[1:(length(n)*0.8)]]
  nazwa_test <-paste(deparse(substitute(Fasta)), "test", sep = "_")
  test <- Fasta[n[-(1:(length(n)*0.8))]]
  assign(nazwa_tr, tr, envir = .GlobalEnv)
  assign(nazwa_test, test, envir = .GlobalEnv)
  stopifnot(intersect(names(tr), names(test)) == 0 )
  rm(list = deparse(substitute(Fasta)), envir = .GlobalEnv)
}

####################
#Tabela z zestawami#
####################


#Funkcja: tworzenie listy z nazwami zmiennych

Lista <- function(org) {
  nazwa <- deparse(substitute(org))
  lista <- ls(pattern = paste0("^", nazwa, "_(cds|ncrna)_(cp|ml)_(tr|test)$"), envir = .GlobalEnv)
  nazwa <- paste(nazwa, "list", sep = "_")
  assign(nazwa, lista, envir = .GlobalEnv)
}

#Funkcja: tworzenie tabeli z nazwami zestawów

Tabela <- function(org) {
  lista <- get(
    paste(deparse(substitute(org)), "list", sep = "_"),
    envir = .GlobalEnv
  )
  
  wyniki <- dplyr::bind_rows(
    lapply(lista, function(x) {
      data.frame(
        id = names(get(x, envir = .GlobalEnv)),
        zestaw = x
      )
    })
  )
  
  assign(
    paste(deparse(substitute(org)), "tabela", sep = "_"),
    wyniki,
    envir = .GlobalEnv
  )
}
