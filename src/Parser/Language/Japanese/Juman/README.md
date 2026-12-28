# Juman.dic

`Juman.dic` is the Japanese dictionary that lightblue reads when it starts.
It is generated from two sets of data that are **not** part of this repository
and are not public:

- the Juman dictionary files: the dictionary of JUMAN++ (`jumanpp-dic-20160401`)
  and the dictionary of JUMAN with the automatically acquired entries (`Juman`),
- the Kyoto University case frame data (`cf.20160114.xml`).

You do not need to generate `Juman.dic` to use lightblue.

## How to generate it

The generator is the executable `buildJumanDic` (`app/Juman/buildJumanDic.hs`).
It writes its results to the standard output only, so it never overwrites
`Juman.dic` by itself.

```
# 1. the case frames of verbs (the XML is read as a stream; it may stay compressed)
zcat cf.20160114.xml.gz | stack exec buildJumanDic -- caseframe > KNPframe.txt

# 2. the dictionary
stack exec buildJumanDic -- dic KNPframe.txt <jumanpp-dic-20160401> <Juman> > Juman.dic.new
```

Check `Juman.dic.new` (the number of lines, and the report on the standard error)
before replacing `Juman.dic` with it.

Other commands:

```
zcat cf.20160114.xml.gz | stack exec buildJumanDic -- show 思う    # the entries of a word in the XML
stack exec buildJumanDic -- dryrun <jumanpp-dic-20160401> <Juman>   # count the lines that are not parsed
```

## Format

One entry a line, tab-separated:
headword, score, part of speech, representative form, reading, source file, case frames.

```
哀願	100	名詞:サ変名詞	哀願	あいがん	ContentW	ガニト#ガニ
```

The lines are sorted by the headword, compared as UTF-8 bytes; the entries of the
same headword are in the order of `jumanDicList` (`ParseJumanDic.hs`).
No entry has an empty headword.

When the two data sets have the same entry (the same headword, part of speech,
representative form and reading), the first one in `jumanDicList`
(`ParseJumanDic.hs`) is kept.

## Modules

- `ParseCaseFrame.hs`: the case frame data (XML) to `KNPframe.txt`
- `ParseJumanDic.hs`: the parser of the Juman dictionary files, and the list of the files that are read
- `ConvertJumanDic.hs`: the Juman dictionary files and `KNPframe.txt` to `Juman.dic`
- `Dictionary.hs`: `Juman.dic` in memory, and the search for the entries whose headword occurs in a sentence
  (a binary search, which relies on the order of the lines; `stack test lightblue:test:jumanDictionary` checks the order)

`KNPframe.txt` is an intermediate file; lightblue does not read it.
