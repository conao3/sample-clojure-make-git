<p align="center"><img src="docs/assets/banner.png" alt="sample-clojure-make-git: A minimal Git written in Clojure to help you learn how Git works inside" width="880"></p>
<p align="center"><strong>A minimal Git written in Clojure to help you learn how Git works inside</strong></p>
<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/sample-clojure-make-git" alt="License"></a> <a href="https://github.com/conao3/sample-clojure-make-git/stargazers"><img src="https://img.shields.io/github/stars/conao3/sample-clojure-make-git?style=flat" alt="GitHub stars"></a></p>
<p align="center"><a href="#quick-start">Quick Start</a> | <a href="#usage">Usage</a> | <a href="#capabilities">Capabilities</a> | <a href="#license">License</a></p>

Understanding how Git stores blobs, tracks staged entries in the index, builds trees, and chains commits is clearer when you build those structures from scratch. `sample-clojure-make-git` is a progressive Clojure tutorial (`sections/section01`, `sections/section02`, `sections/section99`) that implements a working minimal Git CLI (`mgit`).

## Quick Start

Enter the Nix development shell, move into the completed reference section, and build the native binary or start a REPL:

```bash
git clone https://github.com/conao3/sample-clojure-make-git.git
cd sample-clojure-make-git
nix develop
cd sections/section99
make native
```

To experiment interactively in Clojure:

```bash
make repl
```

## Usage

Run `mgit` inside a temporary directory to initialize a repository, stage a file, inspect the index, and create a commit:

```bash
mkdir /tmp/mgit-demo && cd /tmp/mgit-demo
/path/to/sample-clojure-make-git/sections/section99/target/mgit init
echo "hello mgit" > hello.txt
/path/to/sample-clojure-make-git/sections/section99/target/mgit add hello.txt
/path/to/sample-clojure-make-git/sections/section99/target/mgit ls-files --stage
# 100644 <sha1> 0	hello.txt
/path/to/sample-clojure-make-git/sections/section99/target/mgit commit -m "Initial commit"
```

## Capabilities

- **Progressive tutorial structure**: Step through `sections/section01` and `sections/section02`, or inspect the complete implementation in `sections/section99`.
- **Porcelain commands**: `init`, `add`, `commit -m`, and `ls-files --stage`.
- **Plumbing commands**: `hash-object`, `cat-file`, `update-index`, and `write-tree`.
- **Execution modes**: Interactive development via `make repl` and standalone binary compilation via `make native` (`./target/mgit`).

## License

Copyright conao3. Licensed under the [Apache License 2.0](LICENSE).
