
Make sure you have `git-graph` installed

Try to use a font that works well with git-graph symbols

Installation

Using `use-package` and `:vc`
```elisp
(use-package magit-git-graph
  :vc (:url "https://github.com/EyoelYT/magit-git-graph")
  :after magit
  :commands (magit-git-graph magit-git-graph-project magit-git-graph-all))
```

Using `require`
```elisp
(add-to-list 'load-path "~/Projects/magit-git-graph/") ; change this to your own path
(with-eval-after-load 'magit
  (require 'magit-git-graph))
```
