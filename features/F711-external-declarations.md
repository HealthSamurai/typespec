---
id: F711
title: Внешние декларации для библиотек и core
status: implemented
decision: accepted
implementation: implemented
area: modules
origin: TypeScript
levels: {TSP711-02 :warning}
---

# F711 · Внешние декларации для библиотек и core

Внешний контракт задаёт тип существующего Var в EDN, включая
арности, параметры и результат. Typespec читает декларации с
диска или из локального classpath и использует тот же анализ
вызовов, что для исходных сигнатур. Загружать namespace библиотеки
для этого не требуется. Rank-1 generics поддерживаются в обычном
формате extern. [Формат и экспорт](F710-externs-and-exports.md)

Вот локальный набор для вызова стороннего API.

```edn
{vendor/parse [string? :-> map?]
 vendor/identity-value (t/all [a] [a :-> a])}
```

В `typespec.edn` путь к такому файлу указывается в `:externs`.
Код ошибки аргумента приводит к вызову, а связанная позиция
указывает на внешнюю декларацию. Для явной замены встроенного
контракта core требуется `:externs-core :override`. Видимые
определения проверяются по всем объявленным арностям и по телу.

```clojure example
(ns example (:require [unavailable.vendor :as vendor]))

(vendor/parse "source")
```

```text output
3:2  TSP711-02  no external declaration for unavailable.vendor/parse  [warning]
```

Опциональный `TSP711-02` показывает вызов без внешней декларации.
Результат остаётся `t/unknown`, а coverage сохраняет причину
`:missing-extern`.

## Фиксация версии пакета

Для versioned bundle можно закрепить SHA-256 и целевую версию Clojure.

```edn
{:extern-resources ["typespec.exports/vendor.edn"]
 :extern-pins {"classpath:typespec.exports/vendor.edn"
               {:sha256 "<sha256 from emit>" :clojure "1.12.4"}}}
```

Ключом для локального файла служит его путь из `:externs`.
Если версия Clojure не указана в пине, применяется проектная
настройка `:clojure` при её наличии. Несовпадение суммы или
версии даёт `TSP711-01` и отклоняет пакет. Обычные EDN-файлы
читаются как unversioned extern без пина.

`sig` показывает путь источника и признак пина. `contracts --json`
также содержит manifest и происхождение деклараций. Декларация для
библиотеки без видимого тела остаётся доверенным утверждением.

- [Версии, trust и проверка видимого тела](../test/typespec/extern_resources_test.clj)
- [Согласование исходников и sidecars](F130-namespace-sidecars.md)
