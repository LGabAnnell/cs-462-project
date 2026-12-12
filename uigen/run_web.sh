#! /bin/bash

opam exec -- dune build --build-dir "$PWD/_build/browser" --profile browser @web/browser
python3 -m http.server 8000 --bind 127.0.0.1 --directory _build/browser/default/web
