#' ---
#' title: "Projekt na przedmiot Projektowanie Systemów Informatycznych - Analiza Częstości i Modelowanie Tematów w Recenzjach Win."
#' author: "Patrycja Banach, Julia Duplicka, Paulina Gaweł"
#' date:   "07.06.2026"
#' output:
#'   html_document:
#'     df_print: paged
#'     theme: readable      
#'     highlight: kate      
#'     toc: true            
#'     toc_depth: 3
#'     toc_float:
#'       collapsed: false
#'       smooth_scroll: true
#'     code_folding: show    
#'     number_sections: false
#' ---


#fragment odpowiadający za czytelność raportu w HTML
knitr::opts_chunk$set(
  message = FALSE,
  warning = FALSE
)

#' # Wykorzystywane pakiety
# Wykorzystywane pakiety ----
library(tm)
library(wordcloud)
library(tidytext)
library(topicmodels)
library(dplyr)
library(ggplot2)

#' # Dane tekstowe
# Dane tekstowe ----

data <- read.csv("wine_reviews_300.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
corpus <- VCorpus(VectorSource(data$description))

corpus[[1]][[1]] # sprawdzamy jak wygląda nasz pierwszy elemement --> pierwsza opinia

#' # Przetwarzanie i oczyszczanie tekstu
# Przetwarzanie i oczyszczanie tekstu ----

# Normalizacja i usunięcie zbędnych znaków ----
corpus <- tm_map(corpus, content_transformer(function(x) iconv(x, to = "UTF-8", sub = "byte")))

# Funkcja do zamiany znaków na spację
toSpace <- content_transformer(function (x, pattern) gsub(pattern, " ", x))

# Usunięcie zbędnych znaków lub pozostałości url, html itp.

# symbol @
corpus <- tm_map(corpus, toSpace, "@")

# symbol @ ze słowem (zazw. nazwa użytkownika)
corpus <- tm_map(corpus, toSpace, "@\\w+")

# linia pionowa
corpus <- tm_map(corpus, toSpace, "\\|")

# tabulatory
corpus <- tm_map(corpus, toSpace, "[ \t]{2,}")

# CAŁY adres URL:
corpus <- tm_map(corpus, toSpace, "(s?)(f|ht)tp(s?)://\\S+\\b")

# http i https
corpus <- tm_map(corpus, toSpace, "http\\w*")

# tylko ukośnik odwrotny (np. po http)
corpus <- tm_map(corpus, toSpace, "/")

# pozostałość po re-tweecie
corpus <- tm_map(corpus, toSpace, "(RT|via)((?:\\b\\W*@\\w+)+)")

# inne pozostałości
corpus <- tm_map(corpus, toSpace, "www")
corpus <- tm_map(corpus, toSpace, "~")
corpus <- tm_map(corpus, toSpace, "â€“")

corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeWords, stopwords("english"))
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, stripWhitespace)

# usunięcie słów typowych dla recenzji win
corpus <- tm_map(corpus, removeWords, c("wine", "winemaking", "bottle", "taste"))
corpus <- tm_map(corpus, stripWhitespace)

# sprawdzamy pierwszą opinię po oczyszczeniu tekstu
corpus[[1]][[1]]



#' # Stemming
# Stemming ----

corpus_copy <- corpus # kopia korpusu
corpus_stemmed <- tm_map(corpus, stemDocument) # stemming w korpusie

# porównujemy korpus zwykły oraz korpus po stemmingu
corpus[[1]][[1]]
corpus_stemmed[[1]][[1]]

# Uzupełnienie rdzeni słów po stemmingu ----

# funkcja pomocnicza: wykonuje stemCompletion linia po linii
complete_stems <- content_transformer(function(x, dict) {
  x <- unlist(strsplit(x, " "))                  # podziel na słowa
  x <- stemCompletion(x, dictionary = corpus_copy, type="longest") # uzupełnij rdzenie
  paste(x, collapse = " ")                       # połącz z powrotem w tekst
})

# wykonujemy stemCompletion dla całego korpusu
corpus_completed <- tm_map(corpus_stemmed, complete_stems, dict = corpus_copy)





# ssprawdzamy postać pierwszego wpisu po wykonaniu StemCompletion
corpus_completed[[1]][[1]]

#Teraz musimy zadecydować, którego który korpus będiemy wykorzystywać, my decydujemy się na, wykorzystenie zwykłego korpusu stworzonego na początku
# usuwamy puste wpisy 
corpus <- tm_map(corpus_copy, toSpace, "NA")
corpus <- tm_map(corpus_copy, stripWhitespace)

corpus[[1]][[1]]
#' # Tokenizacja
# Tokenizacja ----

#' # Macierz częstości TDM
# Macierz częstości TDM ----

tdm <- TermDocumentMatrix(corpus)

tdm

tdm_m <- as.matrix(tdm)

#' # Zliczanie częstości słów
# Zliczanie częstości słów ----
# (Word Frequency Count)

# Zliczamy same częstości słów w macierzach
v <- sort(rowSums(tdm_m), decreasing = TRUE)
tdm_df <- data.frame(word = names(v), freq = v)
head(tdm_df, 10) # mamy 10 najczęściej występujących słów

#' # Eksploracyjna analiza danych
# Eksploracyjna analiza danych ----
# (Exploratory Data Analysis, EDA)

# Globalna chmura słów
wordcloud(words = tdm_df$word, freq = tdm_df$freq, min.freq = 7, 
          colors = brewer.pal(8, "Dark2"))

# Wyświetlamy top 10
print(head(tdm_df, 10))

#' # TFIDF
# TFIDF ----

#' # Macierz częstości TDM z TF-IDF
# Macierz częstości TDM z TF-IDF ----

tdm_tfidf <- TermDocumentMatrix(corpus,
                                control = list(weighting = function(x) weightTfIdf(x, normalize = FALSE)))

tdm_tfidf


tdm_tfidf_m <- as.matrix(tdm_tfidf)


#' #  Zliczanie częstości słów TFIDF
# Zliczanie częstości słów  TFIDF----
# (Word Frequency Count)


# Zlicz same częstości słów w macierzach
v_tfidf <- sort(rowSums(tdm_tfidf_m), decreasing = TRUE)
tdm_tfidf_df <- data.frame(word = names(v_tfidf), freq = v_tfidf)
head(tdm_tfidf_df, 10)



#' # Eksploracyjna analiza danych TFIDF
# Eksploracyjna analiza danych TFIDF----
# (Exploratory Data Analysis, EDA)


# Chmura słów (globalna)
wordcloud(words = tdm_tfidf_df$word, freq = tdm_tfidf_df$freq, min.freq = 7, 
          colors = brewer.pal(8, "Dark2"))


# Wyświetl top 10
print(head(tdm_tfidf_df, 10))


#' # Topic modeling
# Topic modeling ----
# Wykorzytujemy algorytm LDA (ukryta alokacja Dirichleta)


# Najpierw definiujemy funkcję top_terms_by_topic_LDA, która wczytuje tekst, 
# buduje model LDA dla wskazanej liczby tematów (k) i generuje wykresy słupkowe. 
# Pokazuje po 10 "najbardziej informatywnych" słów dla każdego tematu (słów
# o najwyższym współczynniku beta).


top_terms_by_topic_LDA <- function(input_text, # wektor lub kolumna tekstowa z ramki danych
                                   plot = TRUE, # domyślnie rysuje wykres
                                   k = number_of_topics) # wyznaczona liczba k tematów
{    
  corpus <- VCorpus(VectorSource(input_text))
  DTM <- DocumentTermMatrix(corpus)
  
  # usuń wszystkie puste wiersze w macierzy częstości
  # ponieważ spowodują błąd dla LDA
  unique_indexes <- unique(DTM$i) # pobierz indeks każdej unikalnej wartości
  DTM <- DTM[unique_indexes,]    # pobierz z DTM podzbiór tylko tych unikalnych indeksów
  
  # wykonaj LDA
  lda <- LDA(DTM, k = number_of_topics, control = list(seed = 1234))
  topics <- tidy(lda, matrix = "beta") # pobierz słowa/tematy w uporządkowanym formacie tidy
  
  # pobierz dziesięć najczęstszych słów dla każdego tematu
  top_terms <- topics  %>%
    group_by(topic) %>%
    top_n(10, beta) %>%
    ungroup() %>%
    arrange(topic, -beta) # uporządkuj słowa w malejącej kolejności informatywności
  
  
  
  # rysuj wykres (domyślnie plot = TRUE)
  if(plot == T){
    # dziesięć najczęstszych słów dla każdego tematu
    top_terms %>%
      mutate(term = reorder(term, beta)) %>% # posortuj słowa według wartości beta 
      ggplot(aes(term, beta, fill = factor(topic))) + # rysuj beta według tematu
      geom_col(show.legend = FALSE) + # wykres kolumnowy
      facet_wrap(~ topic, scales = "free") + # każdy temat na osobnym wykresie
      labs(x = "Terminy", y = "β (ważność słowa w temacie)") +
      coord_flip() +
      theme_minimal() +
      scale_fill_brewer(palette = "Set1")
  }else{ 
    # jeśli użytkownik nie chce wykresu
    # wtedy zwróć listę posortowanych słów
    return(top_terms)
  }
  
  
}

# Teraz wykorzytujemy powyższą funkcję do wykrycia tematów pojawiających się w recenzjach wina.
# Testujemy różną liczbę tematów (k).

# k = 2
number_of_topics = 2
top_terms_by_topic_LDA(tdm_df$word)


# k = 3
number_of_topics = 3
top_terms_by_topic_LDA(tdm_df$word)


# k = 4
number_of_topics = 4
top_terms_by_topic_LDA(tdm_df$word)

# k = 6
number_of_topics = 6
top_terms_by_topic_LDA(tdm_df$word)


#' # INTERPRETACJA
# INTERPRETACJA ----

# Analiza macierzy TDM wykazała, że najczęściej występującymi słowami w 
# recenzjach są flavors, fruit, aromas, palate, finish, acidity oraz tannins. 
# Oznacza to, że recenzje koncentrują się głównie na opisie aromatów, nut 
# owocowych, smaku, kwasowości i struktury wina. Są to kluczowe cechy 
# wykorzystywane podczas oceny jakości win.

# Chmura słów potwierdza wyniki analizy TDM. Najbardziej widoczne terminy to 
# flavors, fruit, aromas, palate i finish, co wskazuje na dominację opisów cech 
# wina. Wizualizacja pozwala szybko zidentyfikować najważniejsze pojęcia 
# występujące w recenzjach.

# Analiza TF-IDF pozwoliła wskazać słowa najbardziej charakterystyczne dla 
# poszczególnych recenzji. Wysokie wartości uzyskały m.in. terminy black, ripe
# oraz notes, które lepiej różnicują dokumenty niż najczęściej występujące słowa. 
# Dzięki temu możliwe jest wskazanie pojęć o większej wartości informacyjnej.

# Modelowanie tematów przeprowadzono dla wartości k = 2, 3, 4 i 6. Wraz ze 
# wzrostem liczby tematów model tworzył coraz bardziej szczegółowe grupy słów 
# związane z aromatami, nutami owocowymi, strukturą, kwasowością i finiszem win. 
# Najbardziej interpretowalne wyniki uzyskano dla modeli z 3–4 tematami, które 
# zapewniają równowagę pomiędzy ogólnością a szczegółowością analizy.
