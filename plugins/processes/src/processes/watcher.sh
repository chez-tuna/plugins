# Tuna's end of standard input closes however Tuna ends, a SIGKILL or a
# crash included.
groups=' '
while read -r line; do
  case $line in
    +*) groups="$groups${line#+} " ;;
    -*)
      group=${line#-}
      case $groups in
        *" $group "*) groups="${groups%% "$group" *} ${groups#* "$group" }" ;;
      esac
      ;;
  esac
done
[ "$groups" = ' ' ] && exit 0
for group in $groups; do kill -s HUP -- "-$group" 2>/dev/null; done
sleep 1
for group in $groups; do kill -s KILL -- "-$group" 2>/dev/null; done
