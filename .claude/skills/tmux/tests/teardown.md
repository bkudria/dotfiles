# Shared teardown

Appended to every test document: kills the document's private drive server and removes its state root, so a failed case cannot leave a session running.

```scrut
$ drv kill-server 2>/dev/null; rm -rf "$STATE_ROOT"; true
```
