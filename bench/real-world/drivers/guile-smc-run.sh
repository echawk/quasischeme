# Guile-SMC's command with the system given ("$@"): the state machine of
# Guile-ICS's parser, made from its diagrams, printed.  Its context first,
# which the others load.
log="--log-driver null"
fsm=$PWD/ics/modules/ics/fsm
system="$* -L modules -L ics/modules -e main -s smc-command"
$system context $log --type oop -m "(ics fsm context)" > $fsm/context.scm
for parser in content-line stream; do
  $system compile $log -L ics/modules --fsm-name $parser-parser \
    --fsm-module "(ics fsm $parser-parser)" -U "((ics fsm context) (ics fsm $parser-context))" \
    --validate $fsm/$parser-parser.puml > $fsm/$parser-parser.scm
done
sort $fsm/context.scm $fsm/content-line-parser.scm $fsm/stream-parser.scm
