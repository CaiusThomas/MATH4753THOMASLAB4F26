# Common English words that carry little meaning on their own ("stop
# words"), used by YtubePlot(). Based on the Snowball English list, with
# the apostrophes taken out (YtubePlot() turns "don't" into "dont"), plus
# filler words that are common in speech but not in writing ("um",
# "gonna", "okay").
ytube_stopwords = c(
  # Snowball English stop words
  "i", "me", "my", "myself", "we", "our", "ours", "ourselves", "you",
  "your", "yours", "yourself", "yourselves", "he", "him", "his", "himself",
  "she", "her", "hers", "herself", "it", "its", "itself", "they", "them",
  "their", "theirs", "themselves", "what", "which", "who", "whom", "this",
  "that", "these", "those", "am", "is", "are", "was", "were", "be", "been",
  "being", "have", "has", "had", "having", "do", "does", "did", "doing",
  "would", "should", "could", "ought", "a", "an", "the", "and", "but", "if",
  "or", "because", "as", "until", "while", "of", "at", "by", "for", "with",
  "about", "against", "between", "into", "through", "during", "before",
  "after", "above", "below", "to", "from", "up", "down", "in", "out", "on",
  "off", "over", "under", "again", "further", "then", "once", "here",
  "there", "when", "where", "why", "how", "all", "any", "both", "each",
  "few", "more", "most", "other", "some", "such", "no", "nor", "not",
  "only", "own", "same", "so", "than", "too", "very", "can", "will", "just",
  "now", "also",
  # contractions with the apostrophe removed
  "im", "youre", "hes", "shes", "its", "were", "theyre", "ive", "youve",
  "weve", "theyve", "id", "youd", "hed", "shed", "wed", "theyd", "ill",
  "youll", "hell", "shell", "well", "theyll", "isnt", "arent", "wasnt",
  "werent", "hasnt", "havent", "hadnt", "doesnt", "dont", "didnt", "wont",
  "wouldnt", "shant", "shouldnt", "cant", "cannot", "couldnt", "mustnt",
  "lets", "thats", "whos", "whats", "heres", "theres", "whens", "wheres",
  "whys", "hows", "aint",
  # words that are very common in speech
  "um", "uh", "umm", "uhh", "hmm", "ah", "oh", "okay", "ok", "yeah", "yes",
  "gonna", "wanna", "gotta", "kind", "sort", "like", "really", "actually",
  "basically", "right", "thing", "things", "know", "going", "get", "got",
  "getting", "go", "goes", "say", "said", "see", "look", "let", "want",
  "one", "two", "lot", "way", "make", "much", "many", "well", "still",
  "might", "may", "must", "shall", "even", "back", "come", "take", "put",
  "use", "used", "using", "something", "anything", "everything", "someone",
  "think", "need"
  # note: "mean" is NOT removed, because in a statistics video it is
  # usually the average, not "I mean..."
)
ytube_stopwords = unique(ytube_stopwords)
