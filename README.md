# cljsh

An interactive shell where commands pass Clojure data instead of text, like
Nushell with Clojure as the language.

    ls | where :size gt 10kb | sort-desc :size | select :name :size
    ps | top 5 :mem
    (->> (ps) (map :name) frequencies (sort-by val >) (take 3))
    git status

## Install

Needs Linux and [babashka](https://github.com/babashka/babashka#installation)
1.13.229 or newer.

    git clone https://github.com/doueng/cljsh ~/src/cljsh
    ln -s ~/src/cljsh/bin/cljsh ~/.local/bin/cljsh
    cljsh

## Example

    λ ls src/cljsh | stats :size
    key     value
    ──────  ───────
    count   33
    sum     233546
    mean    7077.15
    min     1181
    median  5917
    max     31265

A line starting with `(` is Clojure; anything else is a command, and a
`(form)` stage gets the data flowing in as its last argument.

## Learn more

The guide, with examples and how it works: https://doueng.github.io/cljsh/

The prompt leads with λ; `(set-prompt-symbol! "$")` in
`~/.config/cljsh/init.clj` picks another symbol, and `set-prompt!` replaces
the prompt.

Type `help` at the prompt. `./check.sh` runs the tests.

## Licence

MIT, see [LICENSE](LICENSE).
