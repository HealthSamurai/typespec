# Typespec — статический тайпчекер для Clojure, сделанный для кода, который пишут агенты

> 🇬🇧 [English](README.md) · 🇷🇺 Русский
>
> Попробуйте [CLI](#попробовать). Поддерживаемые формы и настройки описаны в [справочнике](docs/reference.md) на английском.

Typespec проверяет код на Clojure до запуска, как `tsc` проверяет TypeScript. Он начинает с того, что в коде уже есть: `s/def` для данных, `s/fdef` для сигнатур функций, type hints, условия `:pre` и Java-классы. В рантайм ничего не добавляется.

## Почему сейчас

Статические типы не прижились в Clojure по одной главной причине: люди не хотели писать и поддерживать аннотации. Этой цены больше нет. Большую часть нового кода пишут LLM-агенты, а **агенты не ленивые**: агент может разметить всю кодовую базу и обновлять разметку при каждой правке.

Агентам не хватает другого — быстрой обратной связи. В динамическом языке их типичные ошибки не видны, пока код не запустится: опечатка в ключе, неожиданный nil, аргументы не в том порядке, мапа не той формы, несуществующая функция библиотеки. Тайпчекер сообщает о них за секунды и в виде, с которым агент может работать.

Отсюда распределение ролей:

- **Агенты пишут типы.** Разметка дешёвая, поэтому можно требовать сигнатуру у каждой публичной функции.
- **Тайпчекер судит.** Он один для всех агентов и моделей, и его нельзя уговорить.
- **Люди читают меньше.** Проверить сигнатуру и дифф типов быстрее, чем читать тела функций.

Раз размечает агент, в дизайне есть ограждения, которые тайпчекеру для людей были бы не нужны:

| Ограждение | От чего защищает |
|---|---|
| Декларации типов можно хранить в EDN рядом с исходниками | изменение кода приложения при добавлении типов |
| Baseline отслеживает новые места с `any`, `cast` и `ignore` | подавление проверок ради успешного прогона |
| Baseline сравнивает публичные контракты типов | поломка опубликованного контракта при локальном исправлении |
| `fix --apply` сверяет безопасную правку с проверенным исходником | применение устаревшей правки или появление других диагностик |
| Типы берутся сначала из схем (FHIR Schema, существующие spec), догадки — в последнюю очередь | правдоподобные, но выдуманные типы |
| Один формат JSON, стабильные id ошибок, группировка по первопричине | агент гоняется за пятьюдесятью симптомами одной ошибки |
| Изменения поведения (`:keys!`, новые хинты) идут отдельным PR от разметки | смешанные диффы, которые невозможно ревьюить |

## Как это выглядит

```clojure
(ns app.patients
  (:require [clojure.spec.alpha :as s]
            [clojure.string :as str]))

(s/def ::db map?)
(s/def :patient/id     string?)
(s/def :patient/name   string?)
(s/def :patient/status #{"active" "inactive"})
(s/def ::patient (s/keys :req [:patient/id :patient/status] :opt [:patient/name]))

(s/fdef find-patient
  :args (s/cat :db ::db :id :patient/id)
  :ret (s/nilable ::patient))
(defn find-patient [db id]
  (get db id))

(s/fdef greeting
  :args (s/cat :patient ::patient)
  :ret string?)
(defn greeting [{:patient/keys [name status]}]
  (str (case status "active" "Hi, ")
       (str/upper-case name)))

(defn greet-first [db]
  (greeting (find-patient db 42)))
```

Сохраните пример в `src/app/patients.clj` и запустите команду из каталога проекта.

```
$ java -jar /path/to/typespec.jar check src
src/app/patients.clj:15:3  TSP210-01  compatibility not checked: t/unknown to (s/nilable ::patient) (unknown)  [warning]
  note  src/app/patients.clj:5:8  spec :app.patients/db checks map? but leaves the value type unknown
src/app/patients.clj:21:8  TSP8001  case is not exhaustive: "inactive" is not handled
src/app/patients.clj:22:24  TSP2531  name may be nil: :patient/name is optional in ::patient
  note  src/app/patients.clj:20:33  bound from [:patient/name]
src/app/patients.clj:25:13  TSP2531  (find-patient db 42) may be nil: find-patient returns (s/nilable ::patient)
src/app/patients.clj:25:27  TSP210-01  compatibility not checked: t/unknown to ::db (map?) (unknown)  [warning]
  note  src/app/patients.clj:24:20  parameter db has no type
src/app/patients.clj:25:30  TSP2345  42 is not assignable to :patient/id (string?)

4 error(s), 2 warning(s). Trust: 0 cast, 0 any, 0 ignore.
Sources complete. Found 1, read 1.
Files read.
  src/app/patients.clj
Unknown types. 2 diagnostic(s), 2 known origin(s), 0 diagnostic(s) with unknown origin.
Known causes of unknown types.
  missing-map-value-type  1 diagnostic(s) from 1 origin(s).
  untyped-parameter  1 diagnostic(s) from 1 origin(s).
```

Typespec берёт сигнатуры из `s/fdef` и выводит тип результата `greet-first` из тела функции. Первое примечание ведёт к `::db`. Если это словарь пациентов по идентификатору, замените `map?` на `(s/map-of :patient/id ::patient)` после объявления `::patient`. Второй источник `t/unknown` — параметр `db` у `greet-first`, которому нужна своя сигнатура.

## Попробовать

Понадобится Java 25 или новее. На macOS и Linux с HotSpot скачайте
`typespec` и `typespec.jar` из [пререлиза main](https://github.com/HealthSamurai/typespec/releases/tag/main-preview)
в один каталог. Сверьте обе контрольные суммы SHA-256 с описанием релиза.

```sh
chmod +x typespec
./typespec check --root path/to/project src --summary
```

Если первым аргументом идёт `check`, скрипт ограничивает кучу 256 МиБ.
Для крупного проекта можно задать `TYPESPEC_HEAP=512m ./typespec check src`.
Для остальных команд по умолчанию доступны 384 МиБ кучи и многоуровневая
компиляция для долгих сессий редактора.
[Настройки запуска](docs/reference.md#8-cli-and-json-for-agents)

На любой поддерживаемой платформе можно запустить JAR с настройками JVM по умолчанию.

```sh
java -jar typespec.jar check --root path/to/project src --summary
```

Передайте каталоги для проверки. Без явных путей Typespec берёт `:paths` из
`typespec.edn` или проверяет `src`. Сводка показывает, сколько файлов `.clj`
и `.cljc` найдено и прочитано, перечисляет до пяти прочитанных файлов и
указывает, какие части проекта прочитать не удалось.
Добавьте `--json`, чтобы получить полный список прочитанных файлов.

В сводке диагностики сгруппированы по коду. Сначала идут ошибки, затем
предупреждения. Для каждого кода показаны количество и первый пример
с координатами. Если ошибки есть в нескольких файлах, сводка выделяет
до пяти файлов с наибольшим числом ошибок. Для ошибок и предупреждений
отдельно показано до пяти общих примечаний. Например, три вызова могут
получать `nil` из одного выражения. Примечание укажет на него.
В JSON поле `shared-notes` содержит все повторяющиеся примечания.
В каждой группе `use-sites` показывает число разных мест в коде, а
`diagnostic-ids` связывает группу с полным списком диагностик.
Если одно выражение вызвало несколько ошибок с одним кодом и примечанием,
оно считается одним местом.
На большом проекте можно начать только с групп ошибок.
Для прямого запуска JAR замените `./typespec` на `java -jar typespec.jar`
в следующих командах.

```sh
./typespec check --root path/to/project src --summary --errors-only
```

Уберите `--summary`, чтобы увидеть все места. Добавьте `--errors-only` для списка ошибок
или `--code` для одной группы. Для нескольких групп повторите `--code`.
Итоговые счётчики и код выхода относятся ко всей проверке.

```sh
./typespec check --root path/to/project src --errors-only
./typespec check --root path/to/project src --code TSP2345
```

Чтобы разделить основной код и тесты, передайте оба каталога и выберите
нужную часть отчёта. Фильтр влияет только на отображение.

```sh
./typespec check --root path/to/project src test --source-kind source --errors-only
./typespec check --root path/to/project src test --source-kind test --summary
```

В общем отчёте `--summary` отдельно показывает счётчики для тестов,
если в них есть диагностики. В JSON смотрите `source-kind-counts` и поле
`source-kind` каждой диагностики. Typespec распознаёт тестовые формы
`clojure.test` и внутри обычных файлов.

Когда тест явно ожидает `NullPointerException` через `thrown?` или
`thrown-with-msg?`, проверка учитывает ожидаемое исключение. У ленивого
`for` тело может выполниться уже после выхода из обработчика.
Для `(is (thrown? NumberFormatException (parse-long "oops")))` код
`TSP420-05` объясняет, почему проверка не пройдёт. Парсер возвращает
`nil`, что можно проверить через `(is (nil? (parse-long "oops")))`.

Чтобы посмотреть ошибки одного файла или каталога, оставьте корни проекта
и добавьте `--focus`. При проверке по-прежнему учитываются контракты из
других файлов. Для нескольких путей повторите флаг.

```sh
./typespec check --root path/to/project src --focus src/app/patients.clj --errors-only
```

Скопируйте координаты общего примечания или повторяющегося источника
из сводки в `--related`. Вы увидите все диагностики, которые указывают
на это место, в том числе из других файлов.

```sh
./typespec check --root path/to/project src --related src/app/patients.clj:12:9
```

Для `TSP210-01` флаг `--origin` выбирает одну причину. Используйте
`--origin unknown`, чтобы увидеть случаи без установленного источника.
Добавьте `--summary`, чтобы найти повторные обращения к одному локальному
значению. Координаты из общего примечания можно передать в `--related`.

```sh
./typespec check --root path/to/project src --origin missing-extern
```

Если в строке `Trust` счётчик `ignore` больше нуля, посмотрите, что скрывают
директивы. Команда `./typespec check --root path/to/project src --summary --audit-ignores`
отдельно покажет до пяти подавленных диагностик, начиная с ошибок.
Замените `--summary` на `--json`, чтобы увидеть их все вместе с причинами
из исходного кода. Аудит сохраняет код выхода проверки.

Для повторных локальных проверок попробуйте
`./typespec check --root path/to/project src --incremental --summary`.
Кэш сохраняется в `.typespec/check-cache.edn` в корне проекта.
Замените `--summary` на `--json`, чтобы узнать, сколько файлов проверено
заново и сколько взято из кэша. На маленьких проектах полная проверка
с `--no-incremental` может быть быстрее.

В CI оба флага требуют, чтобы проверка нашла исходники и прочитала все
настроенные входы. JSON содержит полный список файлов, отдельные диагностики,
сгруппированные причины неизвестных типов и сводку вызовов макросов из `TSP7031`.

```sh
./typespec check --root path/to/project src \
  --require-sources --require-complete-sources --json
```

Для намеренно пустой проверки укажите `:paths []` в `typespec.edn` и запустите
`check` с настройками охвата по умолчанию.
[Формат отчёта и коды выхода](docs/reference.md#8-cli-and-json-for-agents)

Чтобы узнать, сколько времени заняли чтение, разбор, построение окружения,
проверка типов и вывод отчёта, добавьте `--extended-diagnostics` к `check`.
Статистика идёт в stderr. С `--json` в stderr выводится отдельный JSON.
Обычный отчёт в stdout и код выхода сохраняются.

`total-ms` измеряет команду проверки без запуска JVM. В `wall-ms` указаны
этапы этой команды. В `check-ms` уже входят проверки условий, аргументов
приватных функций, мультиметодов, тел и эффектов. В `worker-ms` время потоков
суммируется, поэтому оно может превышать время команды. `heap-used-mib`
показывает занятую кучу JVM в конце проверки. Перед передачей статистики
проверьте stderr на посторонние сообщения JVM и библиотек.

Сравните суммарное время проверок в `analysis-ms`, число вызовов
в `analysis-counts` и среднее время одного вызова в `analysis-us-per-call`.
Среднее измеряется в микросекундах по исходному времени работы потоков
до округления. Вложенные проверки учитываются в своей категории.
Если вызовов не было, среднее для этой категории не выводится.

`return-inference` измеряет вывод возвращаемых типов по запросу,
`return-check` — проверку результата по объявленному контракту.
`malli-schema` измеряет чтение схем Malli. Одна корневая схема
со всеми вложенными формами считается одним вызовом. Получение
готовой схемы из кеша не увеличивает счётчик.

При параллельной проверке `parallel-bodies` показывает число потоков
и пакетов форм, суммарное время работы потоков, время самого долгого
пакета, ожидания результатов по порядку и повторной проверки.
Ожидание пересекается с работой потоков. Складывать эти времена нельзя.

Для сравнения двух JAR на закрытом проекте используйте
[скрипт локального сравнения](dev/cold-check/README.md#profiling-a-private-project).
Он запускает четыре JVM в порядке A, B, B, A и оставляет имена файлов,
тексты и идентификаторы диагностик на машине, где идёт проверка.

При запуске через скрипт на Corretto 26 проверка 965 файлов Metabase
потребовала около 300 МиБ памяти на пике в обоих режимах обработки `nil`.
Это включает память за пределами кучи Java. Расход зависит от размера
проекта, подключённых библиотек и параметров JVM.
[Замеры и параметры JVM](dev/cold-check/RESULTS.md#first-reports-and-editor-latency-on-965-metabase-files)
· [Более крупная версия Metabase](dev/cold-check/RESULTS.md#parallel-gc-with-a-2-gib-heap)

По примечаниям к `TSP210-01` можно найти параметр без типа, вызов зависимости
без декларации или макрос, для которого нужно правило проверки. Сводка
группирует предупреждения по месту происхождения и показывает, какие внешние
Vars и пропущенные макросы затрагивают несколько мест. Внешние сигнатуры
подключаются через `:externs` или `:extern-resources`, поддерживаемые формы
макросов описываются через `:macro-contracts`. [Настройка](docs/reference.md#7-configuration)

Чтобы проверить Java-типы и декларации из зависимостей проекта, запустите
скрипт из проекта с его classpath.

```sh
TYPESPEC_CLASSPATH="$(clojure -Spath)" /path/to/typespec check --summary
```

Выполняйте команду в каталоге приложения. Если в его classpath уже есть
Typespec, подключение отдельного JAR может продублировать встроенные
декларации. В репозитории Typespec используйте команду ниже без
`TYPESPEC_CLASSPATH`.

Пререлиз обновляется после успешной сборки текущего `main`. Чтобы собрать
JAR локально и проверить демо, выполните в корне репозитория две команды.

```sh
clojure -T:build uber
TYPESPEC_JAR=target/typespec.jar bin/typespec check --root demo --summary
```

В демо специально оставлены ошибки. Проверка прочитает семь файлов
и завершится с кодом 1.
Команды можно запускать и из исходников.

```
git clone https://github.com/HealthSamurai/typespec && cd typespec
clojure -M:check check --root demo        # маленькое приложение клиники с 23 заложенными ошибками
clojure -M:check check --root demo --json
clojure -M:check sig clinic.billing --root demo
clojure -M:check type-at src/clinic/patients.clj:57:9 --root demo
clojure -M:check coverage --root demo --trust
clojure -M:test                           # сверяет вывод с файлами ожидаемого результата
```

В терминале длинные списки необязательных ключей в `s/keys` сокращаются.
Например, `… +106` означает, что ещё 106 ключей видны в полном сообщении
через `--json`. Список обязательных ключей всегда выводится целиком.

В [демо](demo/README.md) перечислена каждая ошибка: что она делает в рантайме сейчас и что говорит Typespec. Восемь из 23 в рантайме проходят молча: код возвращает неверное значение, и ничего не падает.

Команда `clojure -M:bench` замеряет проверку сгенерированного проекта из 60
файлов и печатает JSON. В отчёте есть время обычной проверки, проверки с пустым
инкрементальным кэшем, попадания в кэш и проверки после правки, которая
затрагивает два файла. Бенчмарк также замеряет запрос типа под курсором
для сохранённого файла и несохранённого буфера. Замеры выполняются в одной
JVM после прогрева. Если JVM предоставляет счётчики аллокаций, JSON также
включает число байт, выделенных в потоке бенчмарка.
Команда `clojure -M:bench 11 --components 100` собирает 11 замеров на 300
файлах. Каждый шаг добавляет модуль с функцией, файл с её вызовом и
независимый модуль.

Укажите `{:typespec/strict :local}` в форме `ns` для строгой проверки
одного namespace. Режим `:transitive` включает статические зависимости.
Для CI снимите эталон базовой ревизии командой `typespec baseline` и
укажите `:baseline "baseline.edn"` в `typespec.edn`. `check` показывает
известные ошибки и блокирует новые ошибки, допущения и регрессии
публичных контрактов. [Конфигурация](docs/reference.md#7-configuration)

**Откуда прототип берёт типы**, в таком порядке:

| Источник | Пример | Написано для Typespec? |
|---|---|---|
| `s/def` | `(s/def :patient/status #{"active" "inactive"})` | нет |
| `s/fdef` | `(s/fdef greeting :args (s/cat :patient ::patient) :ret string?)` | нет |
| type hints | `(defn slug ^String [^String title ^long max] ...)` | нет |
| условия `:pre` | `{:pre [(s/valid? ::invoice invoice) (number? rate)]}` | нет |
| Java-классы с classpath | `(.plusDays date "30")` | нет |
| шаблоны деструктуризации | `[& {:keys! [host port]}]` | нет |
| тело функции | тип результата, если он нигде не объявлен | нет |
| `{:t/sig '[...]}` | короткая запись сигнатуры для кода без `s/fdef` | да |

**Что работает в прототипе** (каждый пункт покрыт `clojure -M:test`): структурные мапы и чтение ключей с подсказками, union литералов и полнота `case`, отслеживание nil и сужение (`if`, `when`, `if-let`, `cond`, `and`/`or`, `some?`), `->` и `some->`, `map`/`filter`/`reduce` по типизированным коллекциям, `assoc`/`update`/`get-in`/`select-keys`/`merge`, `:keys!` и `:missing` из Clojure 1.13, хинты как сигнатуры, проверки хинтов, вызовы Java-методов с перегрузками, предупреждения о reflection с фиксом, несуществующие имена, `#_(t/cast)`/`#_(t/ignore)`/`#_(t/any)` со счётчиками доверия, вывод в JSON, `sig`, `type-at`, `--strict`, `--strict-nil`.

**Работа с проектом.** `check --incremental` переиспользует результаты
проверки. `watch` проверяет изменения, `fix` показывает предлагаемые правки
и применяет безопасные исправления, `serve` принимает запросы редактора,
а `lsp` запускает языковой сервер. Проверяются протоколы, мультиметоды и реализации интерфейсов в `reify`
и `proxy` с доступными контрактами. [CLI и настройка редактора](docs/reference.md#8-cli-and-json-for-agents)

**Поддерживаемые формы.** Вывод generics (`t/all`) ограничен описанными
формами ранга 1. Неописанные макросы могут оставить пробелы в проверке. Настроенные
контракты макросов учитываются как допущения. Сигнатуры Java читаются через
reflection, а отдельные свойства, например возврат получателя, проверяются
по байткоду. [Макросы](docs/reference.md#macros) · [Контракты JVM](docs/reference.md#43-java-types-from-bytecode)

**Первый запуск на настоящем коде.** Три модуля внутренней библиотеки (5800 строк, spec почти нет) проверяются за 1–4 секунды каждый, вместе со стартом JVM. Результат: 1 ошибка и 39 предупреждений. Ошибка настоящая: `BufferedReader` передаётся в параметр с хинтом `^InputStream`, в рантайме это `ClassCastException`. Предупреждения — вызовы через reflection и неописанные макросы проекта. В коде без spec тайпчекеру почти не за что зацепиться, поэтому и находок мало; чтобы дойти до нуля ложных ошибок, понадобилось около десяти правок тайпчекера.

## Ещё примеры

Каждая строка `сейчас` проверена запуском на Clojure 1.13.0-alpha11. В примерах показаны диагностики для приведённого кода. Формулировки в CLI могут отличаться.

### Type hints — это типы

Хинты, которые уже есть в коде, работают как сигнатура, а тайпчекер говорит, когда хинт неверен или стоит не там.

```clojure
(defn slug ^String [^String title ^long max]          ; хинты и есть сигнатура
  (subs (.toLowerCase title) 0 (min max (.length title))))

(slug 42 "hello")
;;    ^^ TSP2345: 42 is not assignable to String
;;       ^^^^^^^ TSP2345: "hello" is not assignable to long
;; сейчас: ClassCastException при запуске

(defn ^long total [xs] (reduce + xs))
;;    ^^^^^ TSP7021: a hint on the name is not a return type; write (defn total ^long [xs] ...)
;; сейчас: каждый вызывающий не компилируется: "Unable to resolve classname: clojure.core$long@…"

(defn first-len
  {:t/sig '[(s/coll-of int?) :-> int?]}
  [ids]
  (let [^String s (first ids)]
;;      ^^^^^^^ TSP2322: hint String contradicts the type: int?
    (.length s)))
;; сейчас: ClassCastException: Long cannot be cast to String
```

### Работа с Java

Java-типы читаются из байткода, поэтому interop проверяется без деклараций. Тайпчекер знает типы, которых не видит компилятор, и может сам вставить хинты, убирающие reflection.

```clojure
(defn size
  {:t/sig '[java.io.File :-> long]}
  [f]
  (.length f))
;; TSP7023: reflective call, but f is known to be java.io.File
;;          fix (safe): (.length ^java.io.File f)
;; сейчас: предупреждение о reflection и медленный вызов; (size "abc") молча вернёт 3

(defn request-id-length ^long [^java.util.Map headers]
  (.length ^String (.get headers "x-request-id")))
;; TSP2531: (.get headers "x-request-id") may be nil: java.util.Map.get may return null
;; сейчас: NullPointerException, когда заголовка нет

(def by-pair
  (reify java.util.Comparator
    (compare [_ a b] (str a b))))
;;                   ^^^^^^^^^ TSP2322: returns string?, but the signature says number? (java.util.Comparator.compare)
;; сейчас: компилируется; ClassCastException при первом сравнении
```

### Деструктуризация

Деструктуризация сверяется с объявленным типом: опечатка в ключе — ошибка, а не молчаливый nil.

```clojure
(defn display-name
  {:t/sig '[::patient :-> string?]}
  [{:patient/keys [id nmae]}]
;;                    ^^^^ TSP2339: :patient/nmae is not a key of ::patient. Did you mean :patient/name?
  (str id " " nmae))
;; сейчас: вернёт "p1 ", и никто не заметит

(s/def :job/retries (s/nilable int?))

(defn next-try
  {:t/sig '[(s/keys :opt [:job/retries]) :-> int?]}
  [{:job/keys [retries] :or {retries 0}}]
  (inc retries))
;;     ^^^^^^^ TSP2531: retries may be nil: :job/retries is (s/nilable int?), and :or applies only when the key is absent
;; сейчас: (next-try {:job/retries nil}) бросает NullPointerException
```

### Clojure 1.13: `:keys!`, обязательные именованные аргументы, `:missing`

Новые директивы бросают исключение в рантайме, когда ключа нет. Typespec сообщает о том же в месте вызова, до запуска.

```clojure
(s/def :address/city string?)
(s/def :contact/address (s/keys :req [:address/city]))
(s/def ::contact (s/keys :req [:contact/id] :opt [:contact/address]))

(defn city
  {:t/sig '[::contact :-> string?]}
  [{{:address/keys! [city]} :contact/address}]
;;                          ^^^^^^^^^^^^^^^^ TSP2741: :keys! below requires :contact/address, but it is optional in ::contact
  city)
;; сейчас: (city {:contact/id "c1"}) бросает "Missing required key: :address/city"

(defn- connect [& {:keys! [host port]}] ...)

(connect :host "localhost")
;; TSP2741: required key :port is missing
;; сейчас: IllegalArgumentException: Missing required key: :port

(defn- register [{:user/keys! [email name] :missing m}]
  (if m
    {:error m}                    ; здесь email и name могут быть nil
    (send-welcome email name)))   ; здесь оба снова сужены до не-nil
```

### Мапы и сужение

```clojure
(assoc patient :patient/status "archived")
;;                             ^^^^^^^^^^ TSP2322: "archived" is not assignable to :patient/status (#{"active" "inactive"})
;; сейчас: в мапе теперь статус, которого не ждёт ни один кусок кода

(get-in bundle [:bundle/entry 0 :entry/resourse])
;;                              ^^^^^^^^^^^^^^^ TSP2339: no such key. Did you mean :entry/resource?
;; сейчас: nil

(defn label
  {:t/sig '[(s/nilable ::patient) :-> string?]}
  [p]
  (if p (:patient/id p) "unknown"))     ; ok: внутри ветки p сужен до ::patient
```

### Что получает агент

Диагностики в JSON, с фиксом, который агент применяет не раздумывая, и команды, чтобы спрашивать про типы, а не угадывать. Это настоящий вывод на демо.

```json
{"id": "a34443c4", "code": "TSP7023", "severity": "warning", "file": "src/clinic/export.clj",
 "range": {"start": [39, 3], "end": [39, 17]},
 "message": "reflective call, but file is known to be java.io.File",
 "fixes": [{"title": "Add hint ^java.io.File", "risk": "safe",
            "edits": [{"range": {"start": [39, 12], "end": [39, 12]}, "text": "^java.io.File "}]}]}
```

```
$ clojure -M:check type-at src/clinic/patients.clj:57:9 --root demo
(s/nilable :clinic/patient)

$ clojure -M:check sig clinic.billing --root demo
line-total     [:clinic/line :-> number?]   ; from s/fdef
total          [:clinic/invoice :-> number?]   ; from s/fdef
new-invoice    [:invoice/id :clinic/patient :-> :clinic/invoice]   ; from s/fdef
with-tax       [:clinic/invoice number? :-> number?]   ; from the body
...
```


## Typespec и TypeScript

`+` — Typespec по дизайну впереди, `=` — та же идея, `−` — впереди TypeScript. Колонка Typespec описывает дизайн; прототип покрывает его часть (см. [Попробовать](#попробовать)).

| | TypeScript | Typespec | |
|---|---|---|:-:|
| Где пишутся типы | синтаксис языка, стирается компилятором | цитированные данные в метаданных, `s/def`, EDN; стирать нечего | = |
| Форма объекта | `interface`, `type` | `s/keys` | = |
| Тип поля | объявляется в каждом интерфейсе | объявляется у ключа, один раз на весь проект | + |
| Структурная типизация, открытые объекты | да | да | = |
| Проверка лишних ключей в литералах | да | да | = |
| Точные (закрытые) объекты | нет | `t/exact` | + |
| Union и литеральные типы | `"a" \| "b"` | `#{"a" "b"}`, `s/or` | = |
| Пересечения | `A & B` | `s/merge`, `t/and` | = |
| Защита от null | `strictNullChecks` | `s/nilable`; правила для nil-punning | = |
| Сужение | `typeof`, `in`, `instanceof`, type predicates | `if`/`when`/`cond`/`case`, `some?`, `instance?`, `contains?`, проверяемые guard-функции | = |
| Полнота разбора | приём с `never` | встроена: `case`, `cond`, закрытые мультиметоды | + |
| Generics с ограничениями | `<T extends X>` | `(t/all [(a :< X)] ...)` | = |
| Утилитные типы | `Pick`, `Omit`, `Partial`, `keyof`, `T[K]` | `t/pick`, `t/omit`, `t/partial`, `t/keys-of`, `t/get` | = |
| Conditional, mapped, template literal types | да | нет | − |
| `unknown` и `any` | да | `t/unknown` и `any?` с причиной | = |
| `as const` | да | `#_(t/const)` | = |
| Обходы | `as`, `@ts-ignore`, `@ts-expect-error` | `#_(t/cast)`, `#_(t/ignore "причина")`, считаются бюджетом доверия | + |
| Перегрузки | да | несколько сигнатур в одном `t/sig` | = |
| Вывод типов | локальный, контекстный для колбэков | локальный; контекстный для `map`/`filter`/`reduce`; частично для `comp`, `partial`, трансдьюсеров | − |
| Модули | файл; `isolatedDeclarations` | namespace; в strict публичные сигнатуры обязательны | = |
| Типы для библиотек | `.d.ts`, DefinitelyTyped | externs в EDN, `typespec.exports/` в jar; экосистемы пока нет | − |
| Типы платформы | `lib.d.ts`, написан руками | Java-типы читаются из байткода | + |
| Номинальные типы | нет (бренды по соглашению) | records и Java-классы; `t/brand` (опция) | + |
| Проверка в рантайме | отдельный инструмент (zod, io-ts) | тот же `s/def` проверяет и в рантайме | + |
| Мутации и вариантность | `readonly`, известные дыры в надёжности | персистентные данные неизменяемы. Типизированные atom и volatile инвариантны | + |
| Макросы | в языке нет | встроенные правила, `:lint-as` и `:macro-contracts` | − |
| Динамический код | `eval` редок | переопределение в REPL, `binding`, `resolve` — обычное дело; тип `t/unknown` | − |
| Данные-DSL | типизированные билдеры и JSX — обычное дело | honeysql, hiccup, конфиги Integrant типизируются как обычные данные, без смысла | − |
| Ключи, собранные в рантайме | template literal types | `t/unknown` или `s/map-of` | − |
| Редактор | tsserver | встроенный LSP с типами рядом с именами, подсказками сигнатур, дополнением ключей, навигацией, поиском употреблений, диагностикой и быстрыми исправлениями | − |
| Инкрементальная проверка | `--incremental`, project references | кеш результатов проверки с инвалидацией по зависимостям | = |
| Постепенное внедрение | `allowJs`, флаги строгости | `:strict`, файл baseline | = |
| Поддержка агентов | текстовые диагностики, language server | JSON со стабильными id и первопричинами, фиксы с уровнем риска, `sig`/`type-at`/`order`, бюджет доверия | + |
| Зрелость | 12+ лет, огромная экосистема | дизайн и прототип | − |

Строки с `−` — честные пределы. Часть из них навсегда: тайпчекер видит файлы, а не запущенный образ REPL, макросы нужно описывать, а данные-DSL получают смысл только при интерпретации. Остальное — вопрос работы: externs для библиотек, редактор, вывод для `comp` и трансдьюсеров.

## Дизайн-решения

У каждого решения есть значение по умолчанию. Там, где реальному проекту может понадобиться другое, есть опция.

**1. Без рантайма.** Typespec не добавляет ни проверок, ни обёрток, ни зависимости. Сигнатуры — цитированные данные в метаданных var; обходы — комментарии `#_`, которые Clojure отбрасывает.
*Опция:* объявления типов можно хранить в файле `.types.edn` рядом с исходником пространства имён. [Файлы объявлений типов](docs/reference.md#22-namespace-sidecars-for-type-only-declarations)

**2. Один язык типов, и это данные.** Подмножество spec-форм плюс несколько форм `t/`. Одна запись используется в `s/def`, сигнатурах, externs, сообщениях об ошибках и JSON: что тайпчекер напечатал, то можно вставить в код. Всё вне подмножества — ошибка, а не молчаливый `any?`.

**3. Ключ = тип.** Квалифицированный ключ `:patient/id` везде означает одно и то же. Это главная идея spec, и благодаря ей переименование и поиск опечаток работают по всему проекту.
*Опция:* для проверки в рантайме объявите ключ через `s/def`. Для статической проверки объявление можно поместить в соседний файл `.types.edn`.

**4. Сигнатуры на границах, вывод внутри.** Публичный контракт можно задать через `s/fdef`, подсказки типов, `{:t/sig '[...]}` или отдельный файл объявлений пространства имён. Typespec проверяет тела по контрактам и может вывести необъявленный возвращаемый тип из известного тела функции. Выведенный тип участвует в проверке её вызовов. В строгих пространствах имён публичные контракты обязательны.
*Опция:* baseline учитывает существующие ошибки и выявляет новые. [Строгость и baseline](docs/reference.md#7-configuration)

**5. Исходник читается, а не загружается.** Декларации берутся из текста файлов. Проверка ns не исполняет его верхний уровень: нет побочных эффектов и нет устаревшего реестра.

**6. Макросы проверяются по правилам и контрактам.** Для макросов core есть встроенные правила. `:lint-as` позволяет использовать готовое правило для макроса проекта, а `:macro-contracts` описывает поддерживаемые формы. Если правило для макроса неизвестно, Typespec сообщает `TSP7031` и возвращает `t/unknown`. [Проверка макросов](docs/reference.md#macros)

**7. Type hints — это типы.** `^String`, `^long` и `^[String]` читаются как типы; функции с хинтами на всём другая сигнатура не нужна. Тайпчекер сообщает о неверных, пропущенных и не туда поставленных хинтах и умеет вставлять доказанные хинты, убирающие reflection. Хинты влияют на компиляцию, поэтому Typespec вставляет их только через явный `fix`.

**8. Java-типы берутся из байткода.** Классы, подтипы, перегрузки, generics и аннотации nullability читаются с classpath. Деклараций для Java писать не нужно.
Значение с хинтом и результат Java-метода — *платформенный тип*, как в Kotlin: nil не проверяется, но место учитывается.
*Опция:* `:strict-nil true` превращает платформенные типы в `T | nil`.

**9. Мапы структурные и открытые.** Тип мапы перечисляет нужные ключи и допускает лишние. Чтение необъявленного ключа — ошибка. Литералы проверяются на лишние ключи против объявленного типа. `t/exact` закрывает мапу.

**10. Деструктуризация проверяется, а не служит источником.** Если тип объявлен, деструктуризация сверяется с ним. `:keys!` и остальное из Clojure 1.13 тайпчекер понимает, но это код, меняющий поведение, поэтому сам Typespec их не ставит и не убирает.

**11. Namespace — это модуль.** Ns проверяется по *сигнатурам* зависимостей, а не по их телам. Это даёт кеш, параллельную проверку и быстрый цикл в редакторе.

**12. У библиотек — externs.** Типы чужих библиотек на Clojure — версионированные EDN-файлы, которые никогда не загружаются как код. Библиотека может поставлять свои внутри jar, как `.d.ts`.

**13. Честные дыры.** Всё недоказанное видно и посчитано: `t/unknown`, `any?` с причиной, cast, externs, платформенные типы. Бюджет доверия не даёт этому числу расти.

**14. Сначала TypeScript.** Где у TypeScript есть ответ, берём его: структурные типы, сужение, union литералов, `unknown` против `any`, `isolatedDeclarations`, коды ошибок. Несколько идей из OCaml и F# (провайдеры типов, бренды, row-полиморфизм) — опциональные расширения, каждое за флагом.

## Рядом с существующими инструментами

| Инструмент | Что это | Почему здесь его мало |
|---|---|---|
| clojure.spec, malli | проверка и генерация в рантайме | проверки срабатывают, когда код уже запущен |
| clj-kondo | быстрый статический линтер, читает исходник | типы поверхностные: арность и простые несовпадения |
| [crabjure](https://github.com/ribelo/crabjure) | линтер в духе clj-kondo на Rust, proof of concept, по своим замерам примерно в 20 раз быстрее clj-kondo | это линтер; его тайпчекер — эксперимент за флагом, типы пишутся в комментариях (`@param`, `@return`) |
| Typed Clojure | настоящая статическая система типов (порт Typed Racket) | загружает проверяемый код, свой синтаксис типов, один мейнтейнер |

Typespec берёт модель чтения у clj-kondo, ядро системы типов у Typed Clojure, запись типов у spec, а продуктовые решения у TypeScript.

## Документы

- [Карточки фич](features/README.md) — предложения из Flow: мотивация, примеры, статус реализации и открытые вопросы.

- [docs/reference.md](docs/reference.md) — язык типов, источники типов, правила системы типов, хинты и Java, externs, обходы, конфиг, CLI и JSON, опциональные расширения, коды ошибок.
- [demo/README.md](demo/README.md) — демо-проект: 23 ошибки, что они делают в рантайме и что сообщает Typespec.
- [PLAN.md](PLAN.md) — архитектура, выбор реализации, что уже есть, этапы, открытые вопросы.
