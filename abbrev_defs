;; -*- coding: utf-8; lexical-binding: t -*-
(define-abbrev-table 'global-abbrev-table
  '(
    ("elmignore" "# elm-package generated files
elm-stuff
# elm-repl generated files
repl-temp-*
# emacs
*~" nil :count 1)
    ("haskellignore" "dist
dist-*
cabal-dev
*.o
*.hi
*.hie
*.chi
*.chs.h
*.dyn_o
*.dyn_hi
.hpc
.hsenv
.cabal-sandbox/
cabal.sandbox.config
*.prof
*.aux
*.hp
*.eventlog
.stack-work/
cabal.project.local
cabal.project.local~
.HTF/
.ghc.environment.*
dist-newstyle/
*.env
*~" nil :count 0)
    ("haskelllanguage" "{-# LANGUAGE   #-} " nil :count 0)
    ("shebang" "#/!/bin/bash" nil :count 3)
    ("shebangperl" "#!/usr/bin/perl" nil :count 1)
    ("shebangpython" "#!/usr/bin/env python3" nil :count 0)
   ))

