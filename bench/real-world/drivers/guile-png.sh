# What Guile-PNG's build writes, for the copy in $PWD: the versions, and
# the parsers that Guile-SMC (in smc/) makes from its diagrams.
set -e
sed 's/@[A-Z_]*@/0.8.0/g' modules/png/version.scm.in > modules/png/version.scm
(cd smc && sh "$DRIVERS/guile-smc.sh")
smc() { ${GUILE:-guile} --no-auto-compile -L smc/modules -L modules -e main -s smc/smc-command "$@"; }
fsm=modules/png/fsm
for parser in signature chunk png; do
  smc compile --log-driver null -L modules --fsm-name $parser-parser --fsm-module "(png fsm $parser-parser)" \
    -U "((png fsm context) (png fsm $parser-context))" --validate $fsm/$parser-parser.puml > $fsm/$parser-parser.new
  mv $fsm/$parser-parser.new $fsm/$parser-parser.scm
done
