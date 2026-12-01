---
id: F210
title: Unknown, any и never
status: implemented
decision: accepted
implementation: implemented
area: core
origin: Typespec
---

# F210 · Unknown, any и never

`t/unknown` описывает значение без точного типа. Его можно хранить,
передавать функции с общим входом и уточнять проверкой вроде `string?`
или `ifn?`. Если конкретный контракт пока нельзя доказать, чекер
сообщает `TSP210-01`. Это предупреждение в обычном режиме и ошибка
при `strict`. Доказанная несовместимость получает обычную
диагностику аргумента или результата.

`any?` разрешает пройти проверку конкретного типа по доверию.
Явная директива `#_(t/any)` учитывается в бюджете доверия.
В отчёте покрытия шаг совместимости через объявленный `any?`
отмечается отдельно как `:any-contract`.

`t/never` доказывает отсутствие нормального результата. `throw`
и корректный `recur` дают этот тип. Объединение веток сохраняет
типы нормальных выходов. Чтобы вызов исходной функции с объявленным
`t/never` считался непроходящим, Typespec проверяет её тело
и совместимость аргументов. Неизвестный или нетипобезопасный вызов
оставляет последующую точку достижимой. Cast к `t/never` требует
того же доказательства.

```clojure example
(ns feature.unknown
  (:require [clojure.string :as str]))

(defn upper
  {:t/sig '[t/unknown :-> string?]}
  [value]
  (if (string? value)
    (str/upper-case value)
    (throw (ex-info "Expected text" {}))))

(defn incomplete
  {:t/sig '[t/unknown :-> string?]}
  [value]
  (str/upper-case value))

(defn unproved-exit
  {:t/sig '[any? :-> t/never]}
  [value]
  value)
```

```text output
14:19  TSP210-01  compatibility not checked: t/unknown to some? (unknown)  [warning]
19:3  TSP2322  returns any?, but the signature says t/never
```

Локальные привязки, объединение веток и поля коллекций могут сохранять
происхождение неизвестного типа. В `coverage` эти сведения появляются
в `type-issues[].origins`. Среди причин есть явный `t/unknown`,
отсутствующий extern, непрочитанный JVM-контракт и неизвестный макрос.
При исчерпании лимита совместимости возвращается
`:inconclusive` с причиной, например `:depth`.

У вызова недекларированной функции тип результата остаётся неизвестным.
Поиск ключа через `get` сохраняет семантику Clojure с отсутствующим
ключом и значением по умолчанию. Для Java-вызова на неизвестном
получателе `TSP7020` сообщает о возможной рефлексии.

- [Проверка совместимости](../test/typespec/types_regression_test.clj)
- [Поток управления и never](../test/typespec/control_flow_test.clj)
- [Происхождение и доверие в отчёте покрытия](../test/typespec/coverage_test.clj)
