#!/bin/bash
# setup.sh FOLDER VERSION: FOLDER/VERSION, a checkout of that release, with the native libraries published for it, in a package folder of its own,
# ADDONS/VERSION, compiled whole, as an install does. `rally` is a link to the checkout there, so versions don't see each other
v=$2; R=$1/$v; export PLTADDONDIR=${ADDONS:-/tmp/addons}/$v; unset RALLY_HOST
case "$(uname)-$(uname -m)" in Darwin-arm64) kind=aarch64-macosx;; Linux-x86_64) kind=x86_64-linux;; *) echo "not known here"; exit 1;; esac
mkdir -p $PLTADDONDIR; cd /tmp; pkg="raco pkg install --scope user --deps search-auto --batch --no-setup --skip-installed"
raco pkg config -u --set catalogs https://download.racket-lang.org/releases/9.3/catalog/ https://pkgs.racket-lang.org
if grep -q "collection 'multi" $R/info.rkt; then $pkg --link --name rally $R
else   # to 0.14 the root was the collection, with rally-platform inside, which raco pkg refuses to link as two packages
  $pkg --link --name rally-platform $R/rally-platform; raco link --user --name rally $R
  $pkg rackunit-lib $(grep -oE "https[^\"]*$kind[^\"]*zip" $R/info.rkt)
fi
raco setup --no-docs --pkgs $(raco pkg show --scope user --all --long | grep -oE '^ *rally-[^ *]+' | grep -vx ' *rally-platform')
cd $R; git ls-files '*.rkt' | grep -vE '^native|rhombus/|tests/|bench/|avalonia|^(rally-)?tools/' > $PLTADDONDIR/files
s=$(date +%s); FILES=$PLTADDONDIR/files racket -l racket/base -l racket/file -e '
(require setup/parallel-build)
(define fs (map path->complete-path (file->lines (getenv "FILES"))))
(exit (if (parallel-compile-files fs #:worker-count 4 #:handler (lambda (id type work msg out err) (when (or (eq? type (quote error)) (and (string? err) (not (string=? err "")))) (eprintf "~a: ~a ~a\n" work msg err)))) 0 1))'
echo "compiled $v: $? in $(( $(date +%s)-s )) s"
