---
id: F530
title: Java generics и nullability
status: implemented
decision: accepted
implementation: implemented
area: java
origin: Clojure
---

# F530 · Java generics и nullability

Typespec сохраняет конкретные Java-параметры, в том числе вложенные.
Параметры можно объявить формой `t/class` в сигнатуре или получить из
JVM-метода. Type hints и сужение по `nil` могут сохранить эти сведения.

У `Map<String,List<String>>` проверка `.get` сохраняет тип списка строк
и допускает отсутствие ключа. Чекер использует JVM-тип `Object` для
аргумента поиска, поэтому числовой ключ здесь допустим. Запись через
`.put` проверяет вложенный параметр инвариантно. Список чисел нельзя
записать как список строк.

```clojure example
(ns feature.java-generics
  (:import java.util.Map java.util.List))

(defn label-length
  {:t/sig '[(t/class Map String (t/class List String)) :-> int?]}
  [^Map labels]
  (if-some [xs (.get labels "title")]
    (.length ^String (.get ^List xs 0))
    0))

(defn replace-label
  {:t/sig '[(t/class Map String (t/class List String)) :-> boolean?]}
  [^Map labels]
  (if-some [xs (.get labels "title")]
    (.add ^List xs 42)
    false))
```

```text output
15:20  TSP2345  42 is not assignable to string?
```

## Чтение и запись Java-коллекций

Для наследуемого публичного Java-метода чекер может восстановить номинальный
тип результата, если он объявлен как параметр класса или интерфейса.
Подстановка проходит по `getAnnotatedSuperclass` и `getAnnotatedInterfaces`.
Например, `StorageOptions$Builder` подставляется вместо `B` в
`ServiceOptions$Builder.setCredentials`. Следующий `.build()` проверяется
на `StorageOptions$Builder`.

Конкретные параметры результата сохраняются и у Java-классов вне
стандартных коллекций. Например, `Bucket.list` возвращает `Page<Blob>`.
`Page.getNextPage()` сохраняет этот параметр, а `Page.getValues()`
передаёт `Blob` через `Iterable` в колбэки Clojure. При подстановке
сохраняется JSpecify nullability аргумента типа. Для параметра метода,
объявленного непосредственно как переменная класса, проверяется тип
переданного значения после выбора JVM-перегрузки.

Для Java-метода, возвращающего `Iterator<T>` или `Enumeration<T>`,
`iterator-seq`, `enumeration-seq`, `.next()` и `.nextElement()`
используют известный класс элемента.
Подстановка через наследование и верхняя граница `? extends T` учитываются.
Например, `JarFile.entries()` даёт `JarEntry`, а `ZipFile.entries()`
даёт `ZipEntry`. Элемент из Java сохраняет platform-nullability.
Для `Iterable<T>`, `Collection<T>` и известных интерфейсов коллекций
тот же тип элемента используется в `for`, `doseq` и колбэках.
Например, `FileSystem.getRootDirectories()` даёт элементы `Path`,
а `supportedFileAttributeViews()` — строки.
Вызов `.iterator()` на таком `Iterable` переносит тип элемента в
`.next()` и `iterator-seq`.
Для `List<T>` известный тип элемента также используется как результат
`.get(int)`, например у списка строк из `Files.readAllLines()`.
`listIterator()` и `listIterator(int)` сохраняют его для `.next()`,
`.previous()` и `iterator-seq`.
Java `Stream<T>` тоже передаёт тип элемента через `.iterator()`.
Например, итератор от `Files.lines()` даёт строки.
`Iterable.forEach` использует известный тип элемента в параметре
переданной функции.
`Stream.filter` использует его при проверке функции-предиката
и сохраняет в возвращаемом потоке.
`Collection.stream()` и `.parallelStream()` переносят тип элемента
из коллекции в поток.
Для возвращаемого `Map<K,V>` и известных интерфейсов карт сохраняются
классы ключа и значения. `.get(Object)` и `.remove(Object)` используют
класс значения и учитывают возможный `nil`. Это работает, например, с `System.getenv()`
через функцию из другого namespace и совместимый hint. `.values()`
передаёт тип значения в Java-итератор и Clojure-колбэки коллекции,
а `.keySet()` передаёт тип ключа. `.forEach(BiConsumer)` использует
оба типа для параметров переданной функции. `.getOrDefault(Object,Object)`
объединяет тип значения с типом переданного значения по умолчанию.
`reduce-kv` использует параметры Java `Map<K,V>` для аргументов
редьюсера, сохраняя JVM platform-nullability обоих типов.
`Objects.requireNonNull` сохраняет тип переданного объекта без `nil`.
Заведомый `nil` даёт `t/never`. У `Objects.requireNonNullElse`
тип второго объекта учитывается, если первый может быть `nil`.
Форма с обоими аргументами `nil` также имеет тип `t/never`.
`Future.get()` и `Future.get(long, TimeUnit)` используют известный тип
успешного результата `future` или `future-call`. Совместимый hint
`^Future` сохраняет его при вызове из другого namespace.

- `java/methods-named` сохраняет стёртые параметры перегрузок и использует
  `getGenericReturnType` для подстановки результата. При совпадающих
  сигнатурах параметров предпочитаются обычные методы перед bridge и
  synthetic методами, затем более конкретные тип результата и владелец.
- При raw-наследовании, неизвестной переменной или недоступной metadata
  используется стёртый тип результата, например класс `List` для
  результата `List<T>` с неизвестным `T`.
- `t/class` принимает конкретные ссылочные аргументы, включая вложенные `t/class`. Чекер сверяет число аргументов и стёртые верхние границы. На границе контракта известные Java-параметры проверяются инвариантно. Стирание, wildcard или недоступный точный аргумент дают неполную проверку.
- `check/java-ret` обрабатывает небольшой список `java/nullable-return?`: например, `Map.get`, `Map.remove(Object)`, `Queue.poll`, `Properties.getProperty(String)` и перегрузку `System.getenv(String)`. Перегрузка `System.getenv()` возвращает карту с обычной platform-nullability. У `System.getProperty` и `Properties.getProperty` с явным значением по умолчанию возможный `nil` определяется его типом. Для остальных неаннотированных результатов используется platform type; `types/platform` не делает примитивы nullable.
- Явные JSpecify `@Nullable` и `@NonNull` на верхнем уровне возвращаемого Java-типа читаются из `AnnotatedType`. `@Nullable` даёт возможный `nil` и в обычном режиме. Для массива аннотация контейнера и аннотация элемента имеют разные позиции. [Спецификация JSpecify](https://jspecify.dev/docs/spec/)
- `@NullMarked` задаёт ненулевой результат для обычного ссылочного типа в своей области. Ближайший `@NullUnmarked` возвращает platform-семантику. Область определяется объявлением метода, включая случай, когда вызов использует класс-наследник. Для результата-переменной типа без явной аннотации сохраняется platform-семантика до подстановки nullability параметров.
- Чтение публичных статических полей и полей экземпляров использует те же аннотации. Возможный `nil` сохраняется при совместимом хинте и при возврате поля из функции в другом namespace.
- Для Java-коллекции с известным классом элемента аннотация параметра типа сохраняется в `List.get`, `Iterator.next`, `iterator-seq`, `for` и `doseq`. Например, `List<@Nullable String>` сообщает о возможном `nil` у элемента и в обычном режиме. Вложенные параметры и wildcard-границы остаются за рамками этого правила.
- У Java-карт аннотации ключа и значения сохраняются при обходе `.keySet` и `.values`, в `.forEach` и `reduce-kv`. У `.getOrDefault` возможный `nil` приходит из хранимого значения или из fallback. У `.get` и `.remove` отсутствие ключа по-прежнему допускает `nil`.
- У записи `Map.Entry` из Clojure-обхода параметризованной Java-карты `.getKey` и `.getValue` сохраняют тип и nullability поля.
- `Map.entrySet` переносит те же сведения в элементы представления и его итератора. Типы полей доступны после `.next`, `iterator-seq` и позиционной деструктуризации.
- `Map.Entry.setValue` проверяет тип и nullability сохраняемого значения. Результат операции получает тип предыдущего значения.
- Совместимый хинт возвращаемого Java-контейнера сохраняет известные параметры и их nullability, когда они выводятся из тела стабильной функции. Например, `^Iterable` сохраняет аннотацию элемента у возвращаемого `List<@Nullable String>`.
- Для Java-коллекций с известным типом элемента `.add`, индексный `.set` и записи через `ListIterator` проверяют совместимость вставляемого значения после выбора JVM-сигнатуры. Явный JSpecify non-null на элементе отклоняет `nil`. Без аннотации сохраняется обычное JVM-допущение для ссылок.
- Для числового литерала запись учитывает класс упаковки. Например, обычный `42` становится `Long` в стёртом `.add(Object)`, поэтому его нельзя записать в `List<Integer>` без явного преобразования.
- Для Java-карт `.put`, `.putIfAbsent` и `.replace` проверяют известные параметры ключа и значения. Поиск и удаление по-прежнему принимают аргументы объявленного JVM-типа `Object`.
- `List.set` возвращает предыдущее значение с типом и nullability элемента. У `Map.put`, `Map.putIfAbsent` и двухаргументного `Map.replace` результат имеет тип значения карты и допускает `nil`, когда предыдущая запись отсутствовала.
- `check/eff` при `:strict-nil` превращает platform type в объединение с `nil`; `method-call` выдаёт `TSP2531` при nullable receiver. Метаданные `:null-return` сохраняют причину для известных nullable-методов, в том числе через hint.
- Перегрузка выбирается по JVM-параметрам. Среди совместимых перегрузок `TSP2531` возникает, если аргумент допускает `nil` и все оставшиеся варианты требуют ненулевое значение в этой позиции по JSpecify. Это правило применяется к методам и конструкторам. Явный `@Nullable` имеет приоритет перед `@NullMarked`, а `strict-nil` учитывает также platform-типы аргументов.

[Тесты](../test/typespec/java_generic_return_test.clj) · [Прогон get-ig](../docs/fhir-registry-result.md#перепроверка-после-f530)

## Границы модели

У объявленной JVM-сигнатуры nullability контейнера и конкретного
вложенного аргумента учитывается независимо. Например, для
`Map<String, @NonNull List<@Nullable String>>` отсутствующий ключ
даёт `nil`, а найденный список может содержать `nil` отдельно.
Аннотации JSpecify в отражаемой сигнатуре читаются через
`AnnotatedType`. Для неизвестных ссылочных позиций действует
platform-семантика и настройка `strict-nil`.

Конкретные параметры, в том числе известные на месте вызова, подставляются
через superclass и интерфейсы. JSpecify-аннотация в объявлении generic-родителя
уточняет nullability в этой позиции. Например, из `JComboBox<String>.getModel()`
чекер получает `ComboBoxModel<String>` и использует `String` для результата
`getElementAt(int)`, унаследованного от `ListModel<E>`.
Raw-типы и нерешённые параметры приводят к неполной проверке
совместимости (`TSP210-01` при передаче к параметризованному контракту).
Из верхней границы wildcard может следовать класс для чтения.
Полный вывод переменных Java generic-методов, wildcard capture
и runtime-invisible аннотации выходят за поддержанный диапазон.

- [Подстановка и nullability](../test/typespec/java_generic_return_test.clj)
- [Java fixture с вложенными параметрами](../test/fixtures/java/typespec/fixture/GenericReturns.java)
