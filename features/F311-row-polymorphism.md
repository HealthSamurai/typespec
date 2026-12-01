---
id: F311
title: Row polymorphism — сохранение остатка мапы
status: implemented
decision: accepted
implementation: implemented
area: data
origin: TypeScript and research
---

# F311 · Row polymorphism — сохранение остатка мапы

`(t/row-assoc r :key T ...)` и `(t/row-dissoc r :key ...)`
описывают результат изменения мапы с параметром формы `r`.
Параметр объявляется в `t/all` и должен иметь доказанное
ограничение мапы. Операторы можно комбинировать в порядке
выполнения. `t/row-assoc` заменяет тип значения по ключу,
а `t/row-dissoc` сохраняет факт отсутствия ключа.

```clojure example
(ns example)

(defn stamp
  {:t/sig '(t/all [(r :< map?) value]
              [r value :-> (t/row-assoc (t/row-dissoc r :temp) :version value)])}
  [row version]
  (assoc (dissoc row :temp) :version version))

(defn label {:t/sig '[string? :-> string?]} [name]
  (let [f stamp]
    (:name (f {:name name :version "old" :temp true} 2))))

(defn mistaken {:t/sig '[string? :-> string?]} [name]
  (:version (stamp {:name name :version "old"} 2)))
```

```text output
14:3  TSP2322  returns 2, but the signature says string?
```

Тело проверяется с жёстким параметром. Оно должно доказать
указанные операции над тем же входом. Каждый вызов сохраняет
остальные поля конкретного аргумента, его ветки объединения и
типизированный хвост. Уже объявленные обязательные или
необязательные поля сохраняют присутствие, пока их не затронет
операция. У известного record учитывается преобразование поля
`^long` или `^double`. Удаление объявленного поля record
делает результат обычной мапой перед следующей записью.

Поддерживаются литеральные keyword в `assoc`/ `dissoc`.
Вычисляемый ключ не даёт символического доказательства. Для
абстрактного record-поля без доказанного представления тип
записанного значения может остаться неполным. Здесь достаточно
параметра всей мапы, операции реализуют конкретное зависимое
подмножество без независимой унификации остатков.

[Вывод без аннотаций](F313-named-map-transformations.md) · [Ограничения generics](F231-generic-obligations.md) · [Тесты](../test/typespec/tuples_and_rows_test.clj)
