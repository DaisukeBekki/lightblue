# README
## What is this repository for?

* *lightblue* is a multi-lingual CCG parser with DTS representations
* Copyright owner: Daisuke Bekki and Bekki Laboratory

## Installing lightblue
### Prerequisite 1: Haskell Stack
In Linux:
```
$ wget -qO- https://get.haskellstack.org/ | sh
```
In Mac:
```
$ brew install haskell-stack
```
See https://docs/haskellstack.org/en/stable/README/#how-to-install for details.

### Prerequisite 2: Installation of Japanese morphological analyzer
One of the following Japanese morphological analyzers must be installed before executing *lightblue*.

- [KWJA](https://github.com/ku-nlp/kwja)

- [JUMAN](http://nlp.ist.i.kyoto-u.ac.jp/EN/index.php?JUMAN) (>= version 7.0) 

- [JUMAN++](https://nlp.ist.i.kyoto-u.ac.jp/?JUMAN%2B%2B) 

### Prerequisite 3: Installation of English morphological analyzer
The following English morphological analyzers must be installed before executing *lightblue*.

- [NLTK](https://www.nltk.org/install.html) & [NLTK data](https://www.nltk.org/data.html)

### Download lightblue
Do the following in the directory under which you'd like to install *lightblue*.
```
$ git clone --depth=1 https://github.com/DaisukeBekki/lightblue.git
```
This operation will create, under the current directory, a new directory *lightblue*.  Henceforth we will refer to the full path to this directory as &lt;lightblue&gt;.

### Configuration and Installation
You need to add the environment variable LIGHTBLUE and set its value as &lt;lightblue&gt;.  You may add the line `export LIGHTBLUE=<lightblue>` to .bashrc, .bash.profile, .bash_profile, or whatever configuration file for your shell.  Then move to &lt;lightblue&gt; and do the following:
```
$ cd <lightblue>
$ stack build
```

Set the permission of the shell scripts `lightblue` to executable.
```
$ chmod 755 lightblue
```

### Oracle embedding (optional)
The lexical oracle (`--enableOracle`) reads a word embedding file `Embedding.csv` (about 20MB; Kobayashi, Daido and Bekki 2026).
This file is not included in the repository. It is distributed as a GitHub Release:

https://github.com/DaisukeBekki/lightblue/releases/tag/oracle-embedding-v1

To download it into `$LIGHTBLUE/data/` (and verify its SHA-256 checksum), run the following script once.
```
$ scripts/fetch-oracle-embedding.sh
```
If you keep the file elsewhere, give its path by `--oracleEmbedding <filepath>`.
You do not need the file unless you specify `--enableOracle`.

## Running lightblue
### Quick Start

To parse a Japanese sentence and get a parsing result in a text format, execute:
```
$ echo 太郎がパンを食べた。 | ./lightblue jp parse -s text
```

To parse an English sentence and get a parsing result, execute:
```
$ echo John loves Mary. | ./lightblue en parse -s text
```

To see a parsing result in HTML formal, execute (choose your browser):
```
$ echo 太郎がパンを食べた。 | ./lightblue jp parse -s html > result.html; firefox result.html
```

If you have a text file (one sentence per line) &lt;corpusfile&gt;, then you can feed its path to *lightblue* by:
```
$ ./lightblue jp parse -s html -f <corpusfile>
```

To parse a JSeM file and execute inferences therein, then you can feed it to *lightblue* by:
```
$ ./lightblue jp jsem -f <jsemfile>
```

### Usage
The syntax of the lightblue command is as follows:
```
./lightblue <lang> <lang's local options> <command> <command's local options> <global options>
```

|Lang    |                           |
|:-------|:--------------------------|
|```jp```|Japanese                   |
|```en```|English (no local options) |

|Local Options for ```jp```                   |Default   | Description                   |
|:--------------------------------------------|:---------|:------------------------------|
|```-m``` or ```--ma {juman\|jumanpp\|kwja}```|```kwja```|Specify morphological analyzer |
|```--filter {knp\|kwja\|none}```             |```none```|Specify node filter            |

|Command         |                                                                       |
|:---------------|:----------------------------------------------------------------------|
|```parse```     |Parse Sentences and returns parsing results.                           |
|```jsem```      |Parse a JSeM file and execute inferences.                              |
|```numeration```|Shows the list of lexical items prepared for parsing the given sentence|
|```version```   |Print the lightblue version.                                           |
|```stat```      |Print the lightblue statistics.                                        |

Each of ```parse ``` and ```jsem``` commands has a set of local options.

|Local Options for ```parse```                     |Default   |Description                                                    |  
|:-------------------------------------------------|:---------|:--------------------------------------------------------------|
|```-o``` or ```--output {tree\|postag}```         |```tree```|Specify the output content.<br>```tree```: Outputs parse trees and their type check results.<br> ```postag```: Outputs only lexical items (Use lightblue a part-of-speech tagger) |

|Local Options for ```jsem```                      |Default   |Description                           |  
|:-------------------------------------------------|:---------|:-------------------------------------|
|```--jsemid <text>```                             |```all``` |Skip JSeM data the JSeM ID of which is not equial to this value.           |
|```--nsample <int>```                             |```-1```  |Specify a number of JSeM data to process (A negative value means all data) |

The global options are common to all commands.

|Global Options                                    |Default   |Description                                                     |
|:------------------------------------------------|:---------|:---------------------------------------------------------------|
|```-s``` or ```--style {text\|tex\|xml\|html\|express}``` |```text```|Show results in the specified format. ```express``` launches an interactive UI.                     |
|```-p``` or ```--prover {Wani\|Null}```          |```Wani```|Choose a prover.<br>```Wani```: Use Wani prover (Daido and Bekki 2020)<br>```None```: Use the null prover (that always returns no diagrams).|
|```-f``` or ```--file <filepath>```              |          |Read input texts from <filepath><br>(Specify '-' to use stdin) |
|```-b``` or ```--beam <int>```                   |```32```  |Set the beam width to <int>                                     |
|```--nparse <int>```                             |```1```  |Search only N-best parse trees for each sentence (A negative value means all trees) |                      |
|```--ntypecheck <int>```                         |```1```  |Search only N-best diagrams for each type checking of a logical form (A negative value means all diagrams) |
|```--nproof <int>```                             |```-1```  |Search only N-best diagrams for each proof search (A negative value means all diagrams) |
|```--maxdepth <int>```                           |```5```   |Set the maximum search depth in proof search (default: 9) |
|```--maxtime <int>```                            |```10000``` |Set the maximum search time in proof search (default: 10000) |
|```--noTypeCheck```                              |          |If specified, show no type checking diagram for each sentence.|
|```--noInference```                              |          |If specified, execute no inference for each discourse.|
|```--time```                                     |          |Show the execution time in stderr.|
|```--verbose```                                  |          |Show type infer/check logs in stderr.|
|```--enableOracle```                             |          |Enable the lexical oracle in proof search.|
|```--oracleEmbedding <filepath>```               |```$LIGHTBLUE/data/Embedding.csv```|Specify path to Oracle `Embedding.csv`.|
|```--enableNegativeOracle```                     |          |Experimental. Treat low oracle scores as negative evidence (requires ```--enableOracle```). See the note below.|

**Experimental negative oracle.** `--enableOracle --enableNegativeOracle` enables a provisional rule for negative goals. When an existing context predicate has matching arguments, the rule queries the existing oracle and accepts a positive score at or below its threshold as negative evidence. Zero is excluded because the oracle returns zero for unknown words. With no flag, negative oracle reasoning is disabled; positive oracle behavior is unchanged.

This is an experiment, not a logically reliable disjointness classifier: a low inclusion score does not imply disjointness. `oracleNeg` marks the generated proof term in the same manner as the existing `oracle` term; independent type checking and end-to-end anaphora evaluation remain to be checked.

|Specific Options for ```express```                      |Default   |Description                           |
|:-------------------------------------------------|:---------|:-------------------------------------|
|```--depth <int>```                      | ```2``` |Set expansion depth of syntactic structures|
|```--noShowCat```                        |     |If specified, hide syntactic categories|
|```--noShowSem```                        |     |If specified, hide semantics|
|```--leafVertical```                     |     |If specified, list lexical items vertically|
|```--lexicalPos {top\|bottom\|none}```  | ```top``` |Position of Lexical Items section. `top`: at the very top, `bottom`: at the very bottom, `none`: hide.|
|```--browser {chrome\|firefox\|default}``` | ```default``` |Choose the browser to launch the Express UI. If omitted, the system default browser is used.|

In the parse mode of ```express```, the proof search queries launched for anaphora resolution during type checking can be saved as `.bin` files. Each file contains one `DTS.DTTdeBruijn.ProofSearchQuery` serialized with the `store` package, and can be read back as follows:
```
import qualified Data.ByteString as BS
import qualified Data.Store as Store
import qualified DTS.DTTdeBruijn as DTT

readQuery :: FilePath -> IO (Either Store.PeekException DTT.ProofSearchQuery)
readQuery path = Store.decode <$> BS.readFile path
```

### For developpers ###
Installing Haskell-mode for Emacs will help.
```
$ sudo apt install haskell-mode
```

The following command creates an HTML document at: `<lightblue>/haddock/doc/html/lightblue/index.html`

```
$ stack build --haddock
```

## Contact ##

* Repo owner: [Daisuke Bekki](https://daisukebekki.github.io/)
