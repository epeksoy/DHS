library(stylo)
getwd()
setwd("~/Desktop/CORPORA/stylo_femalequixote/corpusall/corpus")

tokenized.texts = load.corpus.and.parse(files = "all", ngram.size = 1)
features = make.frequency.list(tokenized.texts, head = 2000)
data = make.table.of.frequencies(tokenized.texts, features, relative = TRUE)
data

################## 1. NETWORK ANALYSIS ############################

stylo_results <- stylo(gui = FALSE,
                  parsed.corpus = tokenized.texts,
                  mfw.min = 100,
                  mfw.max = 2000,
                  mfw.incr = 100,
                  analysis.type = "BCT",
                  consensus.strength = 0.5,
                  distance.measure = "wurzburg",
                  display.on.screen = FALSE,
                  save.distance.tables = FALSE,
                  save.analyzed.features = FALSE,
                  save.analyzed.freqs = FALSE)
