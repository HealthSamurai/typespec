# Feature cards

Каталог Typespec: существующий Clojure, вывод типов, Java, данные, доверие и инструменты.

Основной маршрут: F110 → F120 → F510 → F310 → F220 → F230 → F210. Карточки сгруппированы по смыслу, а не по источнику идеи.

| Группа | Тема |
|---|---|
| F1xx | Источники типов |
| F2xx | Система типов и вывод |
| F3xx | Данные и коллекции |
| F4xx | Функции и диспетчеризация |
| F5xx | Java |
| F6xx | Макросы |
| F7xx | Модули и библиотеки |
| F8xx | Диагностика и доверие |
| F9xx | CLI, редактор и агенты |

Номера сгруппированы по сотням; десятки обозначают темы, единицы — детализацию. Есть резерв для новых карточек. Будущий код диагностики: `TSP<номер карточки>-<номер правила>`, например `TSP210-01`. После выпуска кодов ID постоянны: удалённые номера не переиспользуем. Номер группы не означает порядок реализации. Текущие TSP-коды пока не мигрированы.

`status` — зрелость дизайна; `implementation` — реализация. Примеры без меток example/output иллюстративны, тестовый раннер их не исполняет.
To discuss a feature, open an issue named after its card, for example `F240: narrowing and exhaustiveness`.

| Status | Cards | Meaning |
|---|---|---|
| `implemented` | 64 | works in the prototype; the example in the card is checked by `clojure -M:test` |
| `partial` | 0 | design partly settled; see implementation for code status |
| `designed` | 0 | accepted design; implementation status is separate |
| `proposed` | 0 | an idea under discussion, not yet accepted into the design |

This file is generated from the card headers by `clojure -M:test --update`.

| Card | Feature | Design | Implementation | Area | Origin |
|---|---|---|---|---|---|
| [F110](F110-existing-clojure.md) | Источники типов и их согласование | `implemented` | `implemented` | sources | Typespec |
| [F111](F111-type-hints.md) | Type hints как контракты | `implemented` | `implemented` | sources | Clojure |
| [F112](F112-spec.md) | Spec: s/def и s/fdef | `implemented` | `implemented` | sources | Clojure |
| [F113](F113-destructuring.md) | Деструктуризация | `implemented` | `implemented` | sources | Clojure |
| [F114](F114-preconditions.md) | Предусловия :pre | `implemented` | `implemented` | sources | Clojure |
| [F115](F115-explicit-signatures.md) | Явные сигнатуры t/sig | `implemented` | `implemented` | sources | Clojure |
| [F120](F120-key-is-type.md) | Ключ задаёт тип значения | `implemented` | `implemented` | core | Typespec |
| [F130](F130-namespace-sidecars.md) | Файлы типов рядом с исходником | `implemented` | `implemented` | declarations | Flow |
| [F150](F150-schema-providers.md) | Генераторы типов из схем | `implemented` | `implemented` | sources | Clojure |
| [F210](F210-unknown-any-never.md) | Unknown, any и never | `implemented` | `implemented` | core | Typespec |
| [F220](F220-local-inference.md) | Локальный и контекстный вывод типов | `implemented` | `implemented` | core | Typespec |
| [F230](F230-generics-and-hof.md) | Generics и функции высшего порядка | `implemented` | `implemented` | core | Typespec |
| [F231](F231-generic-obligations.md) | Ограничения generics и проверка обязательств | `implemented` | `implemented` | types | Rust |
| [F232](F232-associated-types.md) | Связанные типы контрактов | `implemented` | `implemented` | types | Rust |
| [F233](F233-function-composition.md) | Композиция функций и частичное применение | `implemented` | `implemented` | core | Clojure |
| [F234](F234-transducers-into.md) | Трансдьюсеры map и filter в into | `implemented` | `implemented` | core | Clojure |
| [F235](F235-transducer-composition.md) | Композиция трансдьюсеров в into | `implemented` | `implemented` | core | Clojure |
| [F240](F240-narrowing-and-exhaustiveness.md) | Сужение, tagged unions и полнота веток | `implemented` | `implemented` | core | Typespec |
| [F250](F250-checked-guards.md) | Проверяемые guard-функции | `implemented` | `implemented` | narrowing | Flow |
| [F251](F251-refinement-evidence.md) | Область действия и инвалидация фактов о типах | `implemented` | `implemented` | types | Research |
| [F260](F260-opaque-refinements.md) | Уточнения spec как номинальные свидетельства | `implemented` | `implemented` | types | Flow |
| [F261](F261-spec-conform.md) | Тип результата s/conform для s/or | `implemented` | `implemented` | types | Clojure |
| [F270](F270-type-operators.md) | Операторы над типами мап | `implemented` | `implemented` | core | Typespec |
| [F271](F271-mapped-types.md) | Mapped types: преобразование полей типа | `implemented` | `implemented` | types | TypeScript |
| [F272](F272-conditional-types.md) | Условные типы и извлечение компонентов | `implemented` | `implemented` | types | TypeScript |
| [F273](F273-template-literal-types.md) | Типы строковых шаблонов | `implemented` | `implemented` | types | TypeScript |
| [F280](F280-literal-preservation.md) | Литералы и проверка без потери типа | `implemented` | `implemented` | core | Typespec |
| [F290](F290-brands.md) | Доменные brands | `implemented` | `implemented` | types | Clojure |
| [F295](F295-recursive-types.md) | Рекурсивные типы | `implemented` | `implemented` | types | Clojure |
| [F310](F310-maps-and-destructuring.md) | Мапы, пути и деструктуризация | `implemented` | `implemented` | core | Typespec |
| [F311](F311-row-polymorphism.md) | Row polymorphism — сохранение остатка мапы | `implemented` | `implemented` | data | TypeScript and research |
| [F312](F312-literal-map-paths.md) | Литеральные пути мап | `implemented` | `implemented` | data | Clojure |
| [F313](F313-named-map-transformations.md) | Сохранение формы мапы через именованные функции | `implemented` | `implemented` | data | Clojure |
| [F320](F320-nil-and-platform.md) | Nil, коллекции и платформенные типы | `implemented` | `implemented` | core | Typespec |
| [F330](F330-tuples-and-nonempty.md) | Tuples, длина и непустые коллекции | `implemented` | `implemented` | data | Clojure |
| [F331](F331-fixed-vector-positions.md) | Длина и позиции в s/tuple | `implemented` | `implemented` | data | Clojure |
| [F340](F340-mutation-and-variance.md) | Изменяемые значения и variance | `implemented` | `implemented` | core | Typespec |
| [F350](F350-records.md) | Records и номинальные классы | `implemented` | `implemented` | data | Clojure |
| [F410](F410-arities-and-apply.md) | Арности, перегрузки и apply | `implemented` | `implemented` | functions | Clojure |
| [F411](F411-apply-fixed-tail.md) | Проверка apply с известными позициями хвоста | `implemented` | `implemented` | functions | Clojure |
| [F412](F412-spec-regex-arities.md) | Арности из s/+ и конечных s/alt | `implemented` | `implemented` | functions | Clojure |
| [F420](F420-control-flow.md) | Throw, assert и try | `implemented` | `implemented` | functions | Clojure |
| [F430](F430-protocols.md) | Протоколы и reify | `implemented` | `implemented` | functions | Clojure |
| [F431](F431-protocol-method-specs.md) | Проверка reify и extend-type по s/fdef | `implemented` | `implemented` | functions | Clojure |
| [F440](F440-multimethods.md) | Multimethod dispatch | `implemented` | `implemented` | functions | Clojure |
| [F450](F450-effects-and-purity.md) | Эффекты и проверяемая чистота | `implemented` | `implemented` | functions | Typespec |
| [F510](F510-jvm-contracts.md) | Чтение контрактов JVM | `implemented` | `implemented` | java | Clojure |
| [F520](F520-java-overloads.md) | Java-вызовы и перегрузки | `implemented` | `implemented` | java | Clojure |
| [F530](F530-java-generics-nullability.md) | Java generics и nullability | `implemented` | `implemented` | java | Clojure |
| [F610](F610-macro-contracts.md) | Макросы и границы проверяемого кода | `implemented` | `implemented` | core | Typespec |
| [F611](F611-conditional-threading.md) | Условные шаги cond-> и cond->> | `implemented` | `implemented` | core | Clojure |
| [F612](F612-core-wrapper-bodies.md) | Проверка тел time, lazy-seq, lazy-cat и future | `implemented` | `implemented` | core | Clojure |
| [F710](F710-externs-and-exports.md) | Контракты библиотек и экспорт интерфейсов | `implemented` | `implemented` | core | Typespec |
| [F711](F711-external-declarations.md) | Внешние декларации для библиотек и core | `implemented` | `implemented` | modules | TypeScript |
| [F720](F720-module-interfaces.md) | Интерфейсы ns и инкрементальная проверка | `implemented` | `implemented` | core | Typespec |
| [F721](F721-var-initialization.md) | Объявление и инициализация Var | `implemented` | `implemented` | modules | Clojure |
| [F722](F722-project-contract-index.md) | Индекс публичных контрактов и использований | `implemented` | `implemented` | modules | Clojure |
| [F723](F723-public-contract-compatibility.md) | Совместимость публичных контрактов между ревизиями | `implemented` | `implemented` | modules | Typespec |
| [F730](F730-strict-namespaces.md) | Строгий режим по namespace | `implemented` | `implemented` | modules | Flow |
| [F810](F810-type-coverage.md) | Покрытие типами | `implemented` | `implemented` | diagnostics | Flow |
| [F820](F820-suspicious-nil-lints.md) | Линты подозрительной обработки nil | `implemented` | `implemented` | diagnostics | Flow |
| [F830](F830-targeted-suppressions.md) | Подавление конкретной диагностики | `implemented` | `implemented` | trust | Flow |
| [F840](F840-trust-budget.md) | Бюджет доверия и baseline в CI | `implemented` | `implemented` | core | Typespec |
| [F910](F910-agent-and-editor.md) | Диагностика, редактор и цикл агента | `implemented` | `implemented` | core | Typespec |
