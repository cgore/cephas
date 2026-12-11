[![Gustave Doré, "St. Peter Delivered from Prison", 1866](St_Peter_Delivered_from_Prison.jpg)](https://commons.wikimedia.org/wiki/File:Peter%27sEscapefromPrison.jpg)

# Cephas

**[View PDF Documentation](documentation/cephas.pdf)**

# Introduction

Cephas explores GPU-based AI in Common Lisp: modern language models, and other approaches that belong on a GPU.

The host program and the model code are Common Lisp.  The GPU is Chorus, through its generic backend, so the same calls run on whatever device Chorus selects.  Utilities and the behavior tests come from [Sigma](https://github.com/cgore/sigma).  [Livermore](https://github.com/cgore/livermore) is a sibling library for evolutionary rules-based learning.

The repository stores Git objects with SHA-256.  Use Git 2.30 or later.

# License

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

* Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
* Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
* Neither the name of Christopher Mark Gore nor the names of other contributors may be used to endorse or promote products derived from this software without specific prior written permission.

**THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS *"AS IS"* AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.**

# Initial Setup

Cephas, Chorus, and Sigma are three checkouts.  Register each `.asd` with ASDF.

## OS Level Setup

### Debian/Ubuntu/etc.

```shell
apt-get install rlwrap sbcl texlive-full
```

### Red Hat/Fedora/etc.

```shell
sudo dnf install sbcl rlwrap curl texlive-scheme-full
```

The GPU toolchain is the one Chorus needs for the backend on that machine.  Chorus documents CUDA, Apple silicon, and AMD.

## Initial Quicklisp Setup

```shell
curl -O https://beta.quicklisp.org/quicklisp.lisp

sbcl --load quicklisp.lisp \
     --eval '(quicklisp-quickstart:install)' \
     --eval '(ql:add-to-init-file)' \
     --eval '(quit)'
```

Chorus's Lisp dependencies:

```lisp
(ql:quickload '("cffi"
                "alexandria"
                "cl-pattern"
                "split-sequence"
                "cl-reexport"
                "cl-ppcre"))
```

# How To Use

```lisp
(asdf:load-system :cephas)
(cephas:devices)
```

`cephas:devices` returns the devices on the current Chorus backend.

The manual sources are in [documentation/](documentation/).  From that directory, `make` builds `cephas.pdf`.
