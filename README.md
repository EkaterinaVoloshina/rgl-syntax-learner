# Inferring Formal Grammars from Syntactically Annotated Corpora

## Requirements


This repository contains code for automatic generation of simple grammars in the formalism of Grammatical Framework (GF). Therefore, you should [install GF](https://github.com/krangelov/gf-core/tree/majestic) first.

## How to use

The algorithm takes a treebank in a given language and produces a draft for a formal grammar in GF similar to grammars in GF [Resource Grammar Library](https://github.com/GrammaticalFramework/gf-rgl). The starting point is a `<LANGUAGE>.hs`, where language is a name of a chosen language. In this file one has to specify:
- language code and name (`cfgIso2`, `cfgIso3`, `cfgLangName`); 
- the name of a treebank, which will be automatically downloaded later (`cfgTreebanks`); 
- all necessary preprocessing functions (`cfgDefaults`, `cfgFilterLemmas`);
- mapping if different from [the standard one](/Learner/Config.hs) (`cfgMapping`).

   
When you have included all necessary information, you can run the algorithm with the following command:

 ```
 runghc <LANGUAGE>.hs <OPTION>
 ```
where `<OPTION>` is one of the following choices:
- `morpho-cats` to learn morphological paradigms. You can also use following options here: 
    - `--min-lexical-forms` to specify the minimum number of forms per analysis;
    - `--analytic-tenses` to check verbs for analytic tense forms.
- `documentation` to automatically create documentations. 
- `syntax` to learn syntax of simple sentences. You can also use following options here: 
    - `--output` to specify an output folder (default="src");
    - `--results` to specify a results folder (default="results");
    - `--size` to specify a size of train data (by default takes all available data);
    - `--stopping` to specify minimal accuracy (default=0.95)
    - `--split` to specify train ratio (default=0.9)
- `pidgin-syntax` to create a string-based draft of a grammar.

You can use `--v` to show output with any of the options.
