# Just a task runner
# <https://github.com/casey/just>

alias be := bench
alias b := build
alias c := check
alias d := doc
alias dt := doctest
alias dtf := doctest-fzf
alias fmt := format
alias f := format
alias m := measure
alias t := test
alias tf := test-fzf
alias mt := many-test
alias mmt := many-many-test
alias to := touch
alias v := verify
alias va := verify-all
alias ta := test-all

# shows this help message
help:
    @just -l

# runs the benchmark
bench:
    cabal bench --enable-tests --benchmark-options='--output a.html'

# builds the library
build *args:
    cabal build {{args}}

# shows all warnings and errors
check:
    cabal build --ghc-options="-fforce-recomp -fno-code"

# builds the library with Core output
core *args:
    cabal build --ghc-options='-ddump-to-file -ddump-prep' {{args}}

# generates Haddock document
doc *args:
    cabal haddock {{args}}

[private]
do *args:
    cabal haddock --open {{args}}

# runs doctest
doctest *args:
    cabal repl --with-ghc=doctest --repl-options='-w -Wdefault' {{args}}

# runs doctest for modules selected with fzf (multi-select with Tab)
doctest-fzf *args:
    #!/usr/bin/env bash
    IFS=$'\n'
    files="$(fd -e hs . src/ | fzf -m {{args}})"
    echo "Target modules:"
    echo "$files" | sed 's/^/- /'
    # --repl-options=fileA\n--repl-options=fileB
    opts=$(printf -- '--repl-options=%s\n' $files)
    cabal repl --with-ghc=doctest --repl-options='-w -Wdefault' --repl-no-load $opts

# runs the lazysegtree example
eg:
    cabal run example-lazy-segtree

# runs treefmt
format:
    nix fmt

# runs cabal-gild
format-cabal:
    #!/usr/bin/env bash
    TEMP_FILE=$(mktemp)
    cat ac-library-hs.cabal | cabal-gild > $TEMP_FILE
    cat $TEMP_FILE > ac-library-hs.cabal
    rm $TEMP_FILE
    # treefmt .

# rebuilds the project and measures the compile time (nix flakes required)
measure:
    cabal clean && cabal build ac-library-hs --ghc-options "-ddump-to-file -ddump-timings" && nix run nixpkgs#time-ghc-modules

# runs local test (parameter example: '-p /SegTree/')
test opts='':
    cabal test --enable-tests --test-options '{{opts}}'

# runs local test for modules selected with fzf (multi-select with Tab)
test-fzf *args:
    #!/usr/bin/env bash
    IFS=$'\n'
    modules=$(fd -e hs . test/ | fzf -m {{args}})
    echo "Target modules:"
    echo "$modules" | sed 's/^/- /'
    # Extract test group names from file paths: test/Tests/Extra/Vector.hs -> Extra.Vector
    patterns=$(echo "$modules" | sed 's|^test/Tests/||; s|\.hs$||; s|/|.|g')
    filter=$(echo "$patterns" | sed 's|.*|/&/|' | paste -sd '\|\|' -)
    cabal test --enable-tests --test-options "-p \"$filter\""

# runs local test a large number of QuickCheck tests
many-test opts='':
    cabal test --enable-tests --test-options '--quickcheck-tests 1000 {{opts}}'

# runs local test a large number of QuickCheck tests
many-many-test opts='':
    cabal test --enable-tests --test-options '--quickcheck-tests 10000 {{opts}}'

# runs local test a large number of QuickCheck tests
mmmt opts='':
    cabal test --enable-tests --test-options '--quickcheck-tests 100000 {{opts}}'

# touches all the verification source files
touch:
    touch verify/app/*

# runs local test for selected online judge problems
verify:
    #!/usr/bin/env bash
    cd verify
    files="$(ls app/*.hs | fzf -m --history .fzf-history)"
    touch $files
    oj-verify run $files --tle 30 -j $(nproc)

# runs local test for all of the online judge problems
verify-all:
    cd verify && touch app/* && oj-verify run app/*.hs --tle 30 -j $(nproc)

# runs all of the local tests
test-all:
    cabal build && just test && just doctest && just verify-all

# runs tests and outputs hpc test coverage
coverage *args:
    cabal test ---enable-coverage {{args}}

# shows where GHC dependencies are installed (are they at `/nix/store`?)
locate-deps:
    ghc-pkg field '*' library-dirs

# checks `actions.lock` and runs `zizmor`
ci-check:
    gh actions-lock
    zizmor . --fix=all
