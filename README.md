Emacs front end
===============

`agentd.el` is an Emacs client for the the
[agentd](https://phikal.github.io/agentd/) coding assistant.  It is
not a replacement for `agentctl`, but complements it and improves
integration of agentd into Emacs.  Features include:

- A comint shell for dialoge (`agentd-shell`)
- A region-sensitive command (`agentd-do`)
- A global minor mode that indicates the daemon state and can lock
  buffers being worked on (`agentd-mode`)

These commands respect `project.el` and will by default start the
agent in the project root.  You can adjust this by invoking the
command with a prefix argument.

Installation
------------

You can download [agentd.el](./agentd.el) and install it using
<kbd>M-x package-install-file</kbd> or by placing it in your User Lisp
directory if you know that the dependencies are all satisfied.

A sample configuration might look something like this

    (agentd-mode +1)
    (keymap-global-set "C-c a a" #'agentd-shell)
    (keymap-global-set "C-c a RET" #'agentd-do)

Tests
-----

Agentd has a test suit that you can run in Emacs after loading
[agentd-test.el](./agentd-test.el) or from a shell session:

```sh
emacs -Q --batch -L . -l agentd.el -l agentd-test.el -f ert-run-tests-batch-and-exit
```
