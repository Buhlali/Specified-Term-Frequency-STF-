ws_remove <- function(x) {
  stopwords <- c('this', 'that', 'these', 'those', 'a', 'an', 'the', 'on', 'in', 'they',
                 'i', 'it', 'is', 'are', 'was', 'were', 'am', 'at', 'ive', 'id', 'up',
                 'and', 'be', 'to', 'of', 'for', 'as', 'but', 'my', 'im', 'or', 'you',
                 'today','tomorrow','yesterday','where','who', 'our', 'your', 'would', 'mine', 'before','after',
                 'could','should','time','feel','time', 'use', 'oh', 'please', 'really', 'because')
  pattern <- paste0("\\b(", paste(stopwords, collapse="|"), ")\\b")
  x <- gsub(pattern, "", tolower(x))
  x <- gsub("[^A-Za-z0-9 ]", "", x)
  x <- trimws(gsub("\\s+", " ", x))
  unlist(strsplit(x, " "))
}



get_synonyms <- function(target_word) {
  row <- syn[tolower(syn$lemma) == tolower(target_word), ]
  if (nrow(row) == 0) {
    return(target_word)
  }
  synonyms <- unlist(strsplit(row$synonyms, "[;|]"))
  unique(c(trimws(synonyms), target_word))
}
get_synonyms("pass")




extended <- function(root) {
  suffixes <- c("e")
  ex_words <- words[grepl(paste0("^", root, "(", paste(suffixes, collapse="|"), ")$"), words)]
  c(root, ex_words)
}
extended("hi")

checke_cache <- local({
  cache <- new.env(parent = emptyenv())
  function(x) {
    if (exists(x, envir = cache, inherits = FALSE)) {
      return(cache[[x]])
    } else {
      out <- check_e(x)
      cache[[x]] <- out
      return(out)
    }
  }
})


check_e <- function(x){ #If it ends in e, should that e be there ?
  ends_e <- endsWith(x, "e")
  if(ends_e) {
    xwno_e <- sub("e$", "", x)
    ext <- extended(xwno_e)
    if (length(ext) > 1) { #do we have a dictionary word ?
    result <- ext[2]; Accept <- TRUE  #Yes so take that word
    } else {
      result <- xwno_e; Accept <- TRUE  #No, so take the old word
    }
  } else {result <- x;  Accept <- FALSE #no removal
  }
  if (!Accept) {
    xadd_e <- paste0(x, "e")
    if (x %in% words) result <- x else result <- xadd_e
  }
  return(result)
}


Stem_Lem <- function(x){
    original <- x
    x[grepl("s$", x)] <- sub("s$", "", x[grepl("s$", x)])
    x[grepl("ing$", x)] <- sub("ing$", "", x[grepl("ing$", x)])
    x[grepl("ed$", x)] <- sub("ed$", "e", x[grepl("ed$", x)])
    oneChar <- nchar(x) <= 1
    x[oneChar] <- original[oneChar]
    fineChar <- !oneChar
    x[fineChar] <-vapply(x[fineChar], checke_cache, FUN.VALUE = character(1))
    return(x)
}


STF <- function(Text,WordVec){
  count <- numeric(length(WordVec))
  cleaned <- ws_remove(Text)
  stem <- Stem_Lem(cleaned)
  stem_low <- tolower(stem)
  syn_list <- lapply(WordVec, function(w) tolower(get_synonyms(w)))
  for (j in 1:length(WordVec)) {
    syn_j <- syn_list[[j]]
    for(i in 1:length(stem)){
      if (stem_low[i] %in% syn_j)
        count[j] <- count[j] + 1
    }
  }
  freq <- count/length(cleaned) #this is a frequency of all non-stop words
  result <- cbind(count,freq) |> data.frame()
  tot_count <- sum(count)
  tot_freq <- sum(freq)
  total <- c(tot_count, tot_freq)
  result <- rbind(result, total) |> data.frame()
  result |> rownames() <- c(WordVec, "Total")
  return(result)
}

pack <- function(){
  words <- suppressWarnings(readLines("words_alpha.txt"))
  environment(check_e)$words <- words
  syn <- read.csv("synonyms.csv")
  environment(get_synonyms)$syn <- syn
}

pack()


Compare <- function(...){
  AnalysisFunc <- list(...)
  df_names <- as.character(match.call())[-1]
  totals <- lapply(seq_along(AnalysisFunc), function(i){
    df <- AnalysisFunc[[i]]
    
    total_row <- df[rownames(df) == "Total", , drop = FALSE]
    total_row$Analysis <- df_names[i]
    total_row
  })
  
  result <- do.call(rbind, totals)
  rownames(result) <- NULL
  return(result)
}

vapply(ws_remove("hi there, hi"), checke_cache, FUN.VALUE = character(1))
STF("hi hi there, hi hi ", c("hi"))
ws_remove("hi there, hi")
Stem_Lem("hi hi there hi hie")
Stem_Lem("hated")
sent <- "I bought this product days ago, absolutely hated it, it doesnt fit and it broke 10 days after buying it, do not recommend, and too expensive!!!!!"
Stem_Lem(sent)

STF(sent, c("broke", "expensive"))


extended("time")
Stem2("buying")

ws_remove(unlist(testing$text[1:20]))


testing <- read.csv("text.csv")
Sad <- c("depressed", "sad", "upset", "helpless", "hate", "scared", "worried", "deprived", "bad", 'hopeless')
Travel <- c("car", "plane", "boat", 'vacation', "travel", "walk", "trip", "explore", "holiday")
Happy <- c("Happy", "Hopeful", "content", "enjoy", "relax", "good", "best")
News <- c("event", "News", "disaster", "weather", "crime", "politics", "president", "Policy", "Law")
Work <- c("deadline", "office", "work", "boss", "coworker", "cient", "salary")
Study <- c("uni", "university", "study", 'book', 'test', 'exam', 'pass', 'fail', 'college', 'school', 'graduate')
Prod <- c('Broken', "malfunction", "expensive", "hate","fake")
sadAnalysis <- STF(unlist(testing$text), Sad)
travelAnalysis <- STF(unlist(testing$text), Travel)
happyAnalysis <- STF(unlist(testing$text), Happy)
workAnalysis <- STF(unlist(testing$text), Work)
newsAnalysis <- STF(unlist(testing$text), News)
studyAnalysis <- STF(unlist(testing$text), Study)
prodAnalysis <- STF(unlist(testing$text), Prod)
Compare(sadAnalysis, happyAnalysis, workAnalysis, newsAnalysis, prodAnalysis, studyAnalysis)

Visualize_bar <- function(Analysis){
  end <- nrow(Analysis)-1
barplot(Analysis[1:end,1], 
        las = 2, 
        col = rainbow(10), 
        main = "Specified Term Frequencies",
        names.arg = rownames(Analysis[1:end,]), axisnames =TRUE)
}
Visualize_bar(studyAnalysis)

length(unlist(testing$text))

Visualize_cloud <- function(Analysis){
end <- nrow(Analysis)-1
library(wordcloud)
wordcloud(words = rownames(Analysis[1:end,]),
          freq = Analysis[,2],
          min.freq = 0,
          max.words = 100,
          random.order = FALSE,
          rot.per = .15,
          colors = brewer.pal(8, "Dark2"),
          scale=c(5,1))
}

Visualize_cloud(studyAnalysis)

#install.packages("devtools")
#install.packages("roxygen2")
