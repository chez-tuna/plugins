# exit-errors

When cleanup code raises while Tuna exits, asks "…; exit anyway?" through `ask`, as Emacs's `kill-emacs` does. Without an answer within 5 seconds, Tuna exits. It asks inside `exit`, so also when code calls `exit` directly, and after the questions `ending`'s commands ask before they call it.
