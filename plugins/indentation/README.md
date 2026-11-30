# indentation

How each line of a buffer is indented: a table from major mode to an indenter, a procedure that returns the column a line's text belongs at or the levels it may take, the columns one level takes and how a mode guesses it from a file, and the procedures that write that indentation. Language plugins give their modes indenters here; `editing`'s `TAB` and `RET` use them.
