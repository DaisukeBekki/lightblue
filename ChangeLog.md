# ChangeLog.md

## 0.6.0.0 (2026-12-29)

Changes since 0.5.0.0 (2025-12-15).

### Breaking changes

- The prover takes a `ProofScope` (`AllProof` or `FirstProofOnly`) (#384).
  - The type of `Prover` is now `ProofScope -> ...`.
  - Type checking searches for all proofs.
  - Inference uses the scope given by the new `--proofscope` option, which defaults to `FirstProofOnly`.
- The default maximum time of proof search (`--maxtime`) is now 3000 ms instead of 100000 ms (#388).
- `Templates` exports `dNot` (`A → ⊥`), and `MyLexicon` uses it instead of the `Not` constructor (#389).
- `LangOptions.jumanDic` has the type `Parser.Language.Japanese.Juman.Dictionary.JumanDic` (#393).
- Empty categories are a language option (#369).
- Express takes its settings as command-line arguments instead of environment variables (#338).

### Japanese parser and lexicon

- Juman.dic has been rebuilt and is sorted by headword, and dictionary lookup uses binary search (#393).
  The previous Juman.dic is kept in the GitHub release `juman-dic-20170331`.
- The program that builds Juman.dic (`buildJumanDic`) has been rewritten with xml-conduit in place of hexpat (#387, #99).
- The morphological analyzer (KWJA or Juman++) keeps running, and each sentence is analyzed once (#336).
- KWJA filter:
  - Proper-noun entries are filtered out for words that KWJA analyzes as common nouns (#291).
  - Words in the second and later sentences are no longer filtered out (#282).
- Lexicon:
  - The two lexical items of 「せ」 are unified (#226).
  - Fixes for disjunctive anaphora (#254, #284, #329).
- Featureless S categories are treated as equal (#370).
- A filtering bug is fixed (#232).

### English

- `fromNLTKtoCCG` covers more of the English lexicon, which solves the 9 problems of the Disjunctive anaphora section (#373).

### DTS: type checker and NLI

- Type checker:
  - The Unpack rule is fixed (#361).
  - De Bruijn indices are shifted correctly in Var, App, Proj Snd and Pair (#351, #347, #348).
  - The sort of a type is computed with a single type inference, for Π and Σ formation and in the type check of a sentence (#320).
- NLI:
  - The type check of one sentence is the function `typeCheckOneSentence`, which Express also uses (#366).
  - The second and later sentences are parsed once rather than once per branch (#368).
- Proof search:
  - Each proof search runs once: `takeNbest` is fixed, and jsem reuses the printed results (#308).
  - Express shows the proof search queries for anaphora resolution, with an optional signature (#311, #274, #275).

### Wani (prover)

- Lexical oracle (#314; #272, #303, #312):
  - `--enableOracle` and `--oracleEmbedding` turn it on and choose its embedding file.
  - `--enableNegativeOracle` (experimental) treats low oracle scores as negative evidence.
  - Embedding.csv is downloaded from GitHub Releases instead of being kept in git.
- The prover uses concurrency (#245).
- An oracle passed in the settings is used on subgoals that meet given conditions (#229).
- Equality can be enabled (`eqEnable`, `QT.enableEquality`) (#236, #302).
- AllProof:
  - It is decided per rule and per subgoal (#293).
  - It works at depth 1 (#300).
- Search control:
  - Later rules are skipped only when a tree matching the goal exists (#304).
  - Once some subgoals prove the goal, the remaining subgoals are not built (#382).
- Goals with proof terms can be used from outside the prover, and their matching is fixed (#294).
- Fixes:
  - `sigmaIntro` for a proof term at the tail that is neither projected nor moved forward (#327).
  - Bound variables that shifted when a child's proof term was put under the λ of `piIntro` (#315).
  - Binder counting in `canBeSame` (#330).
  - `sigmaForward` (#349, #337), with a regression test (#355).
- `disjElim` takes a hypothesis (#360).
- Clean-ups:
  - Deprecated code and a duplicate call are removed (#277).
  - Variable names follow the textbook (#250).
- A README for Wani is added (#230).

### jsem

- The prediction is the first Yes or No among the readings (#318).
- The help text gives the correct option names and defaults (#335).

### Express

- Express is merged into the main program (#252), and its UI labels follow CCG terminology (#225).
- Parsing view:
  - Parse trees are computed once in the background (#342), with a progress page (#344).
  - Each section of the parsing view has its own panel (#345).
  - The view shows the source of each lexical entry (#262) and the score of span preview nodes (#265).
  - `--lexicalPos` sets the position of Lexical Items (#248), and the lex button shows or hides them (#381).
- jsem page (#391):
  - Premises and hypothesis are stacked vertically.
  - Horizontal scrollbars appear at the top.
  - The status bar has cat/sem toggles.
  - Toggles are checkboxes.
- Display:
  - Horizontal scrolling of syntax structures works (#261, #341).
  - Syntactic features (#264) and the rows of Σ types in Chrome (#340) are left-aligned.
  - PUNCT, PERIOD and the body of a negation are shown (#371).
- A shutdown button stops the server (#263), and a message says the server has stopped (#346).
- The browser command does not inherit stdin (#339).

### Tests and CI

- GitHub Actions builds on Ubuntu and macOS (#286), builds the test suite and runs typeCheck (#297, #306, #287).
- New tests:
  - `waniSigmaForward` (#355).
  - `jumanDictionary`, which checks that Juman.dic is sorted (#393).
- `.venv` and `.DS_Store` are added to `.gitignore` (#269, #258).

### Contributors

@DaisukeBekki, @hinarid, @miyagawananako, @kohapizza, @hono-mame, @morning85
