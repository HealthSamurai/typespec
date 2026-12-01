---
id: F271
title: Mapped types: преобразование полей типа
status: implemented
decision: accepted
implementation: implemented
area: types
origin: TypeScript
---

# F271 · Mapped types: преобразование полей типа

`(t/map-fields Source {old new ...} :presence mode)` задаёт
именованное соответствие между полями. Для каждого ключа можно
указать целевой ключ или пару `[new Type]`. В выражении типа
`t/field` обозначает тип присутствующего исходного поля, а
`t/key` — литерал исходного ключа.

```clojure example
(ns example (:require [clojure.spec.alpha :as s]))

(s/def ::id int?)
(s/def ::name string?)
(s/def ::user (s/keys :req-un [::id ::name]))

(defn accept-patch
  {:t/sig '[(t/map-fields ::user
              {:id :user-id :name [:display-name (s/nilable t/field)]}
              :presence :optional) :-> boolean?]}
  [patch]
  true)

(accept-patch {})
(accept-patch {:user-id 42 :display-name nil})
(accept-patch {:user-id nil})
```

```text output
16:15  TSP2322  value of :user-id: nil? is not assignable to ::id (int?)
```

Режим `:preserve` применяется по умолчанию. `:optional` разрешает
отсутствие всех выбранных ключей, `:required` требует их наличия.
Допустимость nil определяется отдельно для каждого поля. Результат
имеет открытую форму, которую можно закрыть через `t/exact` для
одной ветки. Поля вне явного соответствия не входят в форму.

Для объединения каждый исходный ключ должен быть объявлен в каждой
ветке. Варианты результата сохраняются отдельно. Коллизии целевых
ключей, неизвестные формы, отсутствующие исходные поля и более 256
преобразований дают диагностику. Тип поля может использовать обычные
составные типы. Зависимые вложенные операторы пока не вычисляются внутри
шаблона поля.

[Операторы типов](F270-type-operators.md) · [Тесты](../test/typespec/type_operators_test.clj)
