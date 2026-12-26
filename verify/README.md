# verify

Run online judge problems on your local machine with [`tj`](https://github.com/toyboot4e/tj).

## Setup

`nix develop` provides `tj` and `flock`. You also need [`fzf`](https://github.com/junegunn/fzf) and [`just`](https://github.com/casey/just).

Without Nix, install `tj` with Cargo, and `flock` with a package manager of your choice:

```sh
$ cargo install --locked --git https://github.com/toyboot4e/tj
```

## How to run

Select one problem and run the solution on your machine:

```sh
$ just verify
```

Run all the problem solutions:

```sh
$ just verify-all
```

Run only the solutions affected by changes since they last passed:

```sh
$ cd verify
$ tj verify app/*.hs --tle 30 -j $(nproc)
```
