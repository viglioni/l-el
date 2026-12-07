# Plan: fazer `l-el` instalável via Cask/package.el

## Problema

Quando alguém depende de `viglioni/l-el` via Cask com fetcher `:git`:

```elisp
(depends-on "l" :git "https://github.com/viglioni/l-el" :ref "1.1.2")
```

Apenas `l.el` (raiz) é copiado pro elpa do consumer. Os arquivos em `lib/`, `lib/core/`, `lib/l-mode/`, `lib/utilities/` ficam de fora. `l.el` faz `(require 'l-load-path)`, `(require 'l-main)` etc. e quebra com `Cannot open load file`.

**Por que**: o `Cask` do l-el tem só `(package "l.el" "1.1.2" "...")` + `depends-on` — sem `:files`. O package-build (engine que o Cask usa pra construir pacote) aplica o `package-build-default-files-spec`, que matcha `*.el` no root e `lisp/*.el` — nunca `lib/*.el`. Testei `:files` no consumer (`(:defaults "lib/*.el" "lib/core/*.el" ...)`) — Cask passa pro package-build mas o build ignora pra dependências git nesta versão. O fix tem que ser **no l-el**, não no consumer.

## Opções

### Opção A — Restruturar pra layout flat (recomendado)

Mover todo source `.el` pro root. Layout final:

```
l-el/
├── l.el
├── l-load-path.el            ← era lib/l-load-path.el
├── l-main.el                 ← era lib/core/l-main.el
├── l-syntax.el               ← era lib/core/l-syntax.el
├── l-generic.el              ← era lib/core/l-generic.el
├── l-generic-state.el        ← era lib/core/l-generic-state.el
├── l-generic-type-predicates.el  ← era lib/core/l-generic-type-predicates.el
├── l-exception.el            ← era lib/core/l-exception.el
├── l-mode.el                 ← era lib/l-mode/l-mode.el
├── l-function.el             ← era lib/utilities/l-function.el
├── l-typeclasses.el          ← (não vi no listing, conferir se existe)
├── test/                     ← mantém como tá
├── docs/, scripts/, etc.
```

**Por quê**: matcha o `package-build-default-files-spec` automaticamente, sem precisar de `:files`. Convenção idiomática elisp (pacotes grandes usam `lisp/` subdir; pacotes pequenos/médios são flat). Consumers passam a poder fazer só:
```elisp
(depends-on "l" :git "https://github.com/viglioni/l-el" :ref "1.2.0")
```
e funciona out-of-the-box.

**Mudanças necessárias**:
1. `git mv lib/l-load-path.el .` + `git mv lib/core/*.el .` + `git mv lib/l-mode/*.el .` + `git mv lib/utilities/*.el .`
2. `rmdir lib/{core,l-mode,utilities} lib/`
3. `makefile`: trocar `cask exec buttercup -L . -L lib -L test test/` por `cask exec buttercup -L . -L test test/`
4. Conferir se há `load-file-name`-dependent code em algum dos arquivos movidos (provavelmente não — usam `require` por symbol).
5. Conferir se algum teste em `test/` referencia path antigo (`lib/...`).
6. Atualizar `changelog.org`.
7. Release: bump pra `1.2.0` (mudança organizacional, not breaking pro consumer mas estrutura mudou).

**Custo**: ~30min, low-risk.

### Opção B — Manter `lib/` mas adicionar `:files` no `Cask` do l-el

Editar `Cask` do l-el adicionando `:files` no `package`:

```elisp
(package "l.el" "1.1.2" "Modern functional programming utilities and syntax."
         :files ("l.el" "lib/l-load-path.el" "lib/core/*.el" "lib/l-mode/*.el" "lib/utilities/*.el"))
```

**Problema**: Cask `(package ...)` form **não suporta** `:files` — esse atributo só é honrado em recipes MELPA. Não vai funcionar.

Alternativa dentro dessa opção: criar um arquivo `Recipes/l` no root do repo (formato MELPA recipe):

```elisp
(l :fetcher github
   :repo "viglioni/l-el"
   :files ("l.el" "lib/l-load-path.el" "lib/core/*.el" "lib/l-mode/*.el" "lib/utilities/*.el"))
```

**Problema 2**: Cask consumers só consultam recipe files se você submeter pra MELPA. Repo-local não basta — o consumer precisaria especificar `:files` no `depends-on` dele, e (como testei) Cask `:git` fetcher ignora `:files` no consumer pra alguns casos.

**Veredicto**: Opção B é frágil e dependente de comportamento variável do Cask/package-build.

### Opção C — Mover pra `lisp/` ao invés de root

Layout:
```
l-el/
├── lisp/
│   ├── l.el
│   ├── l-load-path.el
│   ├── l-main.el
│   └── ...
```

Matcha um dos defaults do package-build (`lisp/*.el`). Funciona, mas é menos comum pra pacotes pequenos/médios — convenção mais usada em projetos grandes (org-mode, magit). Opção A é mais idiomática pra l-el.

## Recomendação

**Opção A**. Custo baixo, fix permanente, layout idiomático.

## Passos pra executar

```bash
cd ~/personal/l-el

# 1. listar os arquivos pra mover
find lib -name "*.el" -type f

# 2. mover (preservando histórico git)
git mv lib/l-load-path.el .
git mv lib/core/*.el .
git mv lib/l-mode/*.el .
git mv lib/utilities/*.el .

# 3. remover dirs vazias
rmdir lib/core lib/l-mode lib/utilities lib

# 4. ajustar makefile (test command)
sed -i '' 's|-L \. -L lib -L test|-L . -L test|' makefile

# 5. rodar testes pra confirmar nada quebrou
make test

# 6. commit
git add -A
git commit -m "Flatten source layout for ELPA/Cask compatibility"

# 7. bump versão e tag
# (atualizar version em l.el + Cask + changelog.org)
git tag 1.2.0
git push origin main 1.2.0
```

## Verificação (depois do release)

No `elisptv/` (consumer):
```bash
# bump ref no Cask
sed -i '' 's/"1.1.2"/"1.2.0"/' Cask

# limpa cache e reinstala
rm -rf .cask/29.4/elpa/l-*
make deps

# confirma todos os submódulos copiados
ls .cask/29.4/elpa/l-*/    # deve listar l.el, l-load-path.el, l-main.el, l-syntax.el, l-mode.el, etc.

# testa load chain
cask exec emacs -Q --batch -l simple-httpd -l l --eval '(message "ok")'
# deve printar "ok" sem erro
```
