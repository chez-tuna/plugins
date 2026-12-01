# processes

Runs programs as child processes without making typing wait. A process a module starts for itself stops with that module; a process started for the user keeps running across reloads, and modules follow its output again from where they stopped. However Tuna ends, every program it started on pipes ends with it, with the processes that program started in its group.
