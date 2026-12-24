# What Guile-SMC's configure writes, for the copy in $PWD: its version,
# where its modules are, and the command's start.
set -e
for f in modules/smc/version.scm modules/smc/config.scm modules/smc/core/config.scm; do
  sed -e "s#@MODDIR@#modules#; s#@LOGGER@#logger#; s#@[A-Za-z_]*@#0.6.4#g" $f.in > $f
done
{ printf '#!/usr/bin/guile \\\n-e main -s\n!#\n'; sed '1,/^!#/d' utils/smc.in; } > smc-command
