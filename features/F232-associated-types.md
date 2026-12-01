---
id: F232
title: Связанные типы контрактов
status: implemented
decision: accepted
implementation: implemented
area: types
origin: Rust
---

# F232 · Связанные типы контрактов

В `typespec.edn` можно связать тип слота протокола с его
конкретной реализацией. Класс обозначается JVM-именем
`namespace.Class`. Это объявления checker, исходный
`defprotocol` и реализация остаются обычным Clojure.

```edn config
{:associated-types
 {example/Source
  {:slots {:item {example.Ints int? example.Texts string?}}
   :methods
   {read-items
    (t/all [(r :< (t/associated-source example/Source :item))]
      [r :-> (s/coll-of (t/associated example/Source r :item))])}}}}
```

```clojure example
(ns example)

(defprotocol Source (read-items [source]))
(defrecord Ints [] Source (read-items [_] [42]))
(defrecord Texts [] Source (read-items [_] ["text"]))

(defn first-item
  {:t/sig '(t/all [(r :< (t/associated-source Source :item))]
              [r :-> (s/nilable (t/associated Source r :item))])}
  [source]
  (first (read-items source)))

(if-some [value (first-item (->Texts))] (subs value 1) "")
(if-some [value (first-item (->Ints))] (subs value 1) "")
```

```text output
14:46  TSP2345  int? is not assignable to string?
```

`(t/associated Protocol Receiver :slot)` даёт объявленный тип
конкретного получателя. В теле generic-функции проекция остаётся
связанной с жёстким параметром до вызова. Ограничение
`(t/associated-source Protocol :slot)` проверяет наличие проекции
и прямой реализации всех арностей. Чекер специализирует
объявленный контракт метода для каждого зарегистрированного
класса и проверяет тело в этом классе. `first` всё ещё может
вернуть nil, если коллекция пуста.

Поддерживаются видимые `defrecord` и `deftype`. Неизвестная
динамическая реализация не доказывает связь с типом слота.
Метод с существующим `s/fdef` требует единого источника
декларации, конфликт отмечается TSP232-01. Циклы и отсутствующие
слоты получают диагностику. Перенос символических проекций
между проектами потребует версии реестра в формате экспорта.

[Прямые протоколы](F231-generic-obligations.md) · [Тесты](../test/typespec/generic_integration_test.clj)
