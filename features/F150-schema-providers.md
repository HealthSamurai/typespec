---
id: F150
title: Генераторы типов из схем
status: implemented
decision: accepted
implementation: implemented
area: sources
origin: Clojure
---

# F150 · Генераторы типов из схем

Провайдер переводит закреплённые снимки JSON Schema в декларации Typespec. Clojure-код может ссылаться на типы схемы из `:t/sig`. Для неверного аргумента JSON-диагностика связывает позицию в Clojure с файлом схемы и JSON Pointer.

## Подключение

Запишите снимок в `schema.json`. Ниже пример объекта с обязательным целым `id` и необязательным полем `name`, которое может содержать `null`.

```json schema
{"type":"object","properties":{"id":{"type":"integer"},"name":{"type":["string","null"]}},"required":["id"],"additionalProperties":false}
```

Вычислите SHA-256 файла, например командой `shasum -a 256 schema.json`. В `typespec.edn` закрепите файл, имена типов и пути к схемам внутри снимка. Пустой указатель выбирает весь документ.

```edn config
{:schema-provider
 {:provider :json-schema-2020-12
  :artifact "typespec/schema.edn"
  :integers :coerced
  :sources [{:path "schema.json"
             :sha256 "b6d73c8ee23b097d1949579555d8e7a4e2d9121204123bd48550f86218e291c6"
             :types {:account/record ""}}]}}
```

```sh
clojure -M:check schema generate
clojure -M:check schema verify
clojure -M:check check --json
```

`generate` публикует EDN-артефакт после проверки всех снимков и конфликтов. `verify` и обычный `check` сверяют содержимое артефакта с декларациями, полученными из закреплённых байтов. Все три команды работают с локальными файлами. Артефакт содержит версию формата, настройки декодирования, SHA-256 снимков, декларации типов, указатели происхождения и потери точности. Сортировка делает результат воспроизводимым.

## Проверяемый пример

```clojure example
(ns example)

(defn account-id
  {:t/sig '[:account/record :-> integer?]}
  [account]
  (get account "id"))

(account-id {"id" 42})
(account-id {"id" 42 "name" nil})
(account-id {"id" "42"})
(account-id {"name" "Ada"})
```

```text output
10:19  TSP2322  value of id: "42" is not assignable to integer?
11:13  TSP2741  required key id of :account/record is missing
```

При первом ошибочном вызове поле `related` указывает на `schema.json#/properties/id`. При отсутствии обязательного поля появляется `TSP2741`.

## Профиль декодирования и поддержанные ограничения

- Ключи объектов — строки, массивы — векторы, JSON `null` — Clojure `nil`. Схема свойств сохраняет обязательность и nullable независимо. `default` не делает свойство обязательным и не вставляет значение.
- Объекты учитывают `properties`, `required` и `additionalProperties`. Для `additionalProperties: false` лишние ключи отклоняются. Схема в `additionalProperties` задаёт тип дополнительных значений.
- Массивы учитывают `items`, `minItems` и `maxItems`. Доступны `string`, `boolean`, `null`, `number`, `integer`, nullable-пары типов и булевы схемы.
- `:integers :coerced` означает, что декодер приводит математически целые значения, включая JSON `1.0`, к целому Clojure с достаточной точностью. Без этого профиля `integer` требует явного разрешения потери. Тогда статический тип — `number?`.
- `$ref` может указывать JSON Pointer в том же снимке или относительный путь к другому закреплённому снимку. Поддерживается экранирование `~0` и `~1`. Сетевые ссылки и циклы отклоняются.

[JSON Schema 2020-12 Core](https://json-schema.org/draft/2020-12/json-schema-core) · [JSON Schema 2020-12 Validation](https://json-schema.org/draft/2020-12/json-schema-validation)

## Диагностики provider

| Код | Условие |
|---|---|
| `TSP150-01` | Снимок или артефакт отсутствует, SHA-256 изменился, ссылка выходит за пределы закреплённых снимков либо указатель не разрешается |
| `TSP150-02` | Диалект, конструкция, ограничение или цикл вне поддержанного подмножества |
| `TSP150-03` | Одно имя получает разные типы от провайдера, исходного Spec или внешнего EDN |

Совпадающие декларации объединяются. При конфликте сохраняются места обоих объявлений. Если генерация завершилась ошибкой, предыдущий артефакт остаётся доступен для восстановления. Обычный `check` сообщает об устаревании.

Параметр `:loss-policy :allow` разрешает ослабить выбранные ограничения, включая `pattern`, длину строки, диапазон числа и `uniqueItems`. Артефакт перечисляет ослабленные ограничения с исходными указателями. Неизвестные ссылки, рекурсия и неподдержанные составные схемы всё равно дают ошибку. По умолчанию действует `:loss-policy :reject`.

Провайдер строит статические типы декодированных значений. Проверка реального HTTP-ответа остаётся задачей runtime-валидации. Артефакт не регистрирует `s/def` и не создаёт фактов для `s/valid?`. OpenAPI, SQL и полная реализация JSON Schema выходят за пределы адаптера.

[Регрессии провайдера](../test/typespec/schema_provider_test.clj)
