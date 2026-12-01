---
id: F273
title: Типы строковых шаблонов
status: implemented
decision: accepted
implementation: implemented
area: types
origin: TypeScript
---

# F273 · Типы строковых шаблонов

`(t/template piece ...)` строит конечный тип строк. Часть может быть
строкой, типом из конечного набора строковых литералов, ссылкой на
именованный тип или вложенным шаблоном. Результат проверяется как
обычное объединение литералов.

```clojure example
(ns example (:require [clojure.spec.alpha :as s]))

(s/def ::action #{"created" "deleted"})
(defn accept-event
  {:t/sig '[(t/template "user/" ::action) :-> boolean?]}
  [event]
  true)

(accept-event "user/created")
(accept-event "user/other")
```

```text output
10:15  TSP2345  "user/other" is not assignable to (t/template "user/" :example/action)
```

Пустая строка участвует в конкатенации. Часть типа `t/never` даёт
пустое множество строк. Широкий `string?`, неполный тип, неизвестная
ссылка и циклическая ссылка дают диагностику. Число комбинаций в
каждом шаге ограничено 256, длина каждой строки — 4096 единиц UTF-16.
Превышение бюджета останавливает нормализацию. Вычисление происходит
в type-only контрактах без исполнения Clojure.

[Сохранение литералов](F280-literal-preservation.md) · [Тесты](../test/typespec/type_operators_test.clj)
