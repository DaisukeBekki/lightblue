from nltk.tag import pos_tag
from nltk.tokenize import word_tokenize
from nltk.stem import WordNetLemmatizer
import json

lemmatizer = WordNetLemmatizer()

def wordnet_pos(tag):
  if tag.startswith('V'):
    return 'v'
  if tag.startswith('N'):
    return 'n'
  if tag.startswith('J'):
    return 'a'
  if tag.startswith('R'):
    return 'r'
  return None

def lemmatize(word, tag):
  if tag in ('NNP', 'NNPS'):
    return word
  p = wordnet_pos(tag)
  if p is None:
    return word.lower()
  return lemmatizer.lemmatize(word.lower(), p)

def pos_tagger(text):
  tokens = word_tokenize(text)
  tagged_tokens = pos_tag(tokens)
  json_data = [{'word':word, 'pos':tag, 'lemma':lemmatize(word, tag)} for word, tag in tagged_tokens]
  json_str = json.dumps(json_data)
  return json_str

# if __name__ == "__main__":
text = input().strip()
print(pos_tagger(text))
