# sly-highlight

Dynamic syntax highlighting for Common Lisp buffers using [Sly](https://github.com/joaotavora/sly).

Queries the connected Lisp image to classify symbols and applies semantic highlighting:

- **Core CL functions/macros** - keyword face (violet)
- **User-defined functions/macros** - function name face (white)
- **Variables** (local bindings, parameters, defvars) - variable name face (blue)
- **Package prefixes** (e.g., `pkg:sym`) - gold

## Installation

### Using use-package + straight

```elisp
(use-package sly-highlight
  :straight (:host github :repo "ralii/sly-highlight")
  :hook (sly-mode . sly-highlight-buffer-symbols))
```

### Using quelpa

```elisp
(quelpa '(sly-highlight :fetcher github :repo "ralii/sly-highlight"))
(require 'sly-highlight)
```

### Doom Emacs

Add to `~/.doom.d/packages.el`:

```elisp
(package! sly-highlight :recipe (:host github :repo "ralii/sly-highlight"))
```

Add to `~/.doom.d/config.el`:

```elisp
(use-package! sly-highlight
  :hook (sly-mode . sly-highlight-buffer-symbols))
```

Then run `doom sync`.

### Manual

Clone the repository and add to your load path:

```elisp
(add-to-list 'load-path "/path/to/sly-highlight")
(require 'sly-highlight)
```

## Usage

Highlighting is applied automatically when:
- Compilation finishes (`C-c C-c`, `C-c C-k`, etc.)
- Switching to a Lisp buffer

To manually refresh highlighting:

```
M-x sly-highlight-buffer-symbols
```

## Requirements

- Emacs 25.1+
- Sly 1.0.0+
- Active Sly connection to a Lisp image
