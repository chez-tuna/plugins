# editorconfig

Reads the EditorConfig files of a project, the `.editorconfig` files in a file's folder and the folders above it, as Emacs's `editorconfig-mode` does, and sets the file's buffer's indentation style and step, tab width, final newline and trimming of trailing whitespace from them as file-local values, which beat any mode's own and lose to what the user sets by hand.
