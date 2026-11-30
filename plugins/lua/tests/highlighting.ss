(import (tuna) (test) (lua) (treesit-install-test installed))

(test "Lua is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become lua:mode
    "-- Greets.\nlocal M = {}\n\n--[[ Long\ncomment ]]\nfunction M.greet(name)\n  local s = [[raw]]\n  return \"hi \" .. name, nil, true\nend\n\nreturn M\n"
    '(("-- Greets." comment) ("local" keyword) ("M" constant) ("--[[ Long\ncomment ]]" comment) ("function" keyword.function)
      ("M" constant) ("greet" function) ("name" variable.parameter) ("local" keyword) ("[[raw]]" string)
      ("return" keyword.return) ("\"hi \"" string) ("nil" constant.builtin) ("true" boolean) ("end" keyword.function)
      ("return" keyword.return) ("M" constant))))
