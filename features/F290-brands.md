---
id: F290
title: Доменные brands
status: implemented
decision: accepted
implementation: implemented
area: types
origin: Clojure
---

# F290 · Доменные brands

Brand добавляет статическую идентичность скалярному значению.
Например, `(t/brand string? :domain/user)` и
`(t/brand string? :domain/order)` оба представляют строки, но
контракт различает их в аргументах и результатах.

Включите расширение в `typespec.edn`.

```edn config
{:brands true}
```

Форму `(t/brand Base :qualified/id)` можно объявить в `:t/sig`,
extern или sidecar. Именованный sidecar-тип позволяет использовать
один контракт через квалифицированный ключ.

```edn sidecar
{:example/user-id (t/brand string? :example/user-id)
 example/user-label [:example/user-id :-> string?]}
```

```clojure example
(ns example)

(defn user-label [id] (subs id 0))

(defn assume-user-id
  {:t/sig '[string? :-> :example/user-id]}
  [input]
  #_(t/cast :example/user-id) input)

(defn keep-id {:t/sig '(t/all [a] [a :-> a])} [id] id)

(user-label (keep-id (assume-user-id "checked")))
(user-label "plain")
```

```text output
13:13  TSP2345  "plain" is not assignable to ::user-id ((t/brand string? :example/user-id))
```

Функция, которая принимает базовый тип, может принять значение с его
brand. Обратный переход требует явного доверенного cast или другого
контракта, который возвращает этот brand. Хинты Java сохраняют
совместимую метку. Возврат обычной строки, например из `str`,
даёт строковый тип. Обобщённая identity может сохранить сам brand.

Разные скалярные представления для одного ID в декларациях дают
`TSP290-01` со ссылкой на другое объявление. Литеральные уточнения
той же базы допустимы. Поддерживаются обычные простые скаляры
и одиночные скалярные литералы. Изменяемые значения и размерностная
арифметика требуют отдельного контракта.

Явный cast учитывается в бюджете доверия. Для требования успешной
runtime-проверки определённого Spec используйте
[`t/validated`](F260-opaque-refinements.md).

- [Функции, локальные связывания, хинты и nil](../test/typespec/spec_args_test.clj)
- [Sidecar, generic identity и конфликт баз](../test/typespec/extern_resources_test.clj)
