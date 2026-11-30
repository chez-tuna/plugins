(import (tuna) (test) (sql) (treesit-install-test installed))

(test "SQL is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become sql:mode
    "-- Users.\nCREATE TABLE users (\n  id INTEGER PRIMARY KEY,\n  name TEXT NOT NULL\n);\n\nSELECT name, count(*) FROM users WHERE name = 'it''s' GROUP BY name;\n"
    '(("-- Users." comment) ("CREATE" keyword) ("TABLE" keyword) ("users" type) ("INTEGER" type.builtin) ("PRIMARY" keyword)
      ("KEY" keyword) ("TEXT" type.builtin) ("NOT" keyword.operator) ("NULL" type.builtin) ("SELECT" keyword) ("FROM" keyword)
      ("users" type) ("WHERE" keyword) ("'it''s'" string) ("GROUP" keyword) ("BY" keyword.operator))))
