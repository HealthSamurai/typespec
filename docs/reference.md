# Typespec — reference

Details behind the design in [README.md](../README.md). Implementation and milestones: [PLAN.md](../PLAN.md). Status: this is the design; the prototype implements part of it (the list is in the README, section "Try it").

## 1. Type language

Types are **data in spec style**: a subset of spec forms plus `t/` forms. They are never evaluated by Typespec.

```clojure
string?  keyword?  boolean?  uuid?  inst?            ; basic types
map?  vector?  set?  seq?  fn?                        ; untyped containers
int?     double?   number?                           ; int? = long-like values, not arbitrary numbers
nil?     any?      t/unknown  t/never                ; any? = explicit opt-out, unknown = "narrow first"
#{"active" "inactive"}  #{:get :post}                ; literal unions
(s/nilable T)   (s/or :a A :b B)                     ; union
(s/keys :req [:patient/id] :opt [:patient/name])     ; map with qualified keys (structural)
(s/keys :req-un [:patient/id])                       ; unqualified key :id, type from :patient/id
(s/coll-of T :kind vector?)  (s/map-of K V)  (s/tuple A B)
(s/coll-of T :kind vector? :min-count 1 :max-count 4)
(s/merge A B)                                        ; input must satisfy both = intersection of requirements
(s/cat :a A :b B)  (s/alt :a A :b B)                 ; argument lists, as in s/fdef
(s/* T)  (s/+ T)  (s/? T)                            ; repeated and optional arguments
String  long  java.time.Instant                      ; Java classes and primitives
(t/class java.util.List String)                      ; Java generics
(t/array String)                                     ; Java arrays
(t/platform String)                                  ; from a hint or Java: nil is not checked (section 4)
(t/fn [A B :-> R])                                   ; function
(t/all [a (r :< T)] [...])                           ; generics with bounds
(t/exact (s/keys ...))                               ; no extra keys
(t/and A B)  (t/pick T :k ...)  (t/omit T :k ...)  (t/partial T)  (t/keys-of T)  (t/get T :k)
(t/keys-str {"id" string?})                          ; string keys (JSON before keywordization)
(t/keys {:req [...]} :rest (s/map-of keyword? any?)) ; known keys + a typed tail
(t/atom T)  (t/chan T)                               ; mutable types are invariant
(t/opaque javax.sql.DataSource)                      ; a value you may pass around but not look into
(t/brand string? :patient/id)                        ; optional, see README "Optional extensions"
```

This is the **whole** grammar. Tool output (errors, `sig`, `type-at`, JSON) uses only these forms, so it can be pasted back. In prose below, `T | nil` is shorthand for `(s/nilable T)`.

**Where each form may appear.** Plain spec forms can go in `s/def` and `s/fdef` (real spec, works without Typespec). `t/` forms are type-only, so they appear only where nothing is evaluated: in a quoted `{:t/sig '...}`, in `typespec/types.edn`, and in externs.

**Map type operators.** `t/pick` and `t/omit` select or drop declared fields and preserve their types and requiredness. `t/partial` makes top-level fields optional and preserves the type of each present value. `t/keys-of` returns the union of declared required and optional keys, or `t/never` for an empty shape. `t/get` gives the type of reading a declared field, adding `nil` for an optional key. The input of each operator must resolve to a single declared `s/keys` shape. The resulting maps remain open. These operators are supported in `:t/sig` and external EDN declarations.

Rules the type checker makes explicit:

- In a Spec declaration, `s/and` narrows comparable scalar types from its initial value-preserving predicates and can retain a following `s/keys` or `s/tuple` input shape. For example, `(s/and number? int?)` accepts integers. Refinements such as positivity and predicates after a conformer may remain unchecked.
- Unary Spec predicates can express literal membership with `#(contains? #{:get :post} %)` or alternatives such as `#(or (list? %) (vector? %))`. The checker extracts these types from source and uses them in enclosing map and function contracts. [F112](../features/F112-spec.md)
- A form outside the grammar produces `TSP9001 not a type`, not a silent `any?`.
- Named specs can describe recursive maps and collections. For example, `(s/def :fhir/extension (s/keys :opt-un [:fhir/extension]))` describes a recursive map with an optional child. Ordinary project checks retain the field and index path to a nested mismatch. [Recursive types](../features/F295-recursive-types.md)

---

## 2. Where types come from

| What | Source | Where it is written |
|---|---|---|
| value of key `:ns/k` | `(s/def :ns/k T)`, or an entry in `typespec/types.edn` | alongside domain code (`specs.clj`), or type-only in EDN |
| entity shape | `(s/def ::patient (s/keys ...))` | same place |
| public function signature | `s/fdef`, or type hints on every parameter and the result, or `{:t/sig '[...]}` in the `defn` attr-map | next to the function |
| parameter types without a signature | `:pre` conditions: `(string? x)`, `(s/valid? ::spec x)` | in the function |
| return type without a signature | inferred from the body | — |
| Java classes and methods | bytecode on the classpath | — |
| private function signature | not required; inferred locally | — |
| local values | inference | — |
| third-party libraries | externs | `typespec/externs/` |

### 2.1 `t/sig` — signatures as data

```clojure
(defn find-patient
  {:t/sig '[::ctx :patient/id :-> (s/nilable ::patient)]}
  [ctx id]
  ...)
```

This is a regular `defn` attr-map. The type is **quoted**, so the compiler simply stores it in var metadata without executing anything. Typespec reads it from source. Multiple arities and overloads are written as follows:

```clojure
{:t/sig '([:fhir/id :-> (s/nilable :fhir/resource)]
          [:fhir/type :fhir/id :-> (s/nilable :fhir/resource)])}
```

`s/fdef` is also supported for code that already uses it: the type checker reads the `s/fdef` form from source. If a function has both `t/sig` and `s/fdef`, they must match; otherwise, it produces `TSP2790`.

In `s/fdef` and `s/fspec`, finite `s/alt` branches describe alternative argument lists. A trailing `s/+` requires at least one argument of its element type. An `apply` with a statically known tail uses the same arity checks as a direct call. Unsupported argument regexes report `TSP9002`. [Supported forms and limits](../features/F412-spec-regex-arities.md)

Keys from other namespaces are written with an alias; `(:require [app.patient :as-alias patient])` gives the alias without loading the namespace.

Why not `^{:t ...}` on parameters? Metadata on a map-shaped parameter is lost during `fn` expansion, while unquoted metadata in an attr-map is evaluated. One quoted signature per function means one place, with no exceptions.

### 2.2 `typespec/types.edn` — type-only declarations

```clojure
;; typespec/types.edn — data, never loaded by Clojure
{:patient/id      (t/brand string? :patient/id)       ; refines (s/def :patient/id string?)
 :app/handler     (t/fn [:ring/request :-> :ring/response])
 :legacy/row      (s/map-of keyword? any?)            ; a key that has no s/def at all
 app.legacy/run   [:legacy/row :-> any?]}             ; a symbol = signature of a var (sidecar)
```

Keywords declare key types, symbols declare var signatures. A sidecar signature is for code you cannot or do not want to touch; if the var also has `t/sig`, the two must match (`TSP2790`). With `:signatures :sidecar` in the config, `annotate` writes every signature here and leaves source files untouched.

`typespec check` discovers `src/app/text.types.edn` beside a checked `src/app/text.clj` or `.cljc` file. Var keys belong to the namespace declared in that source. The checker applies their signatures to the source bodies and to calls from other namespaces.

A key may be declared in `s/def`, in `types.edn`, or both. If both exist, the EDN type must be a subtype of the spec (`TSP2791` otherwise). `annotate` writes new key types here by default: adding an `s/def` is not behavior-neutral, because spec validates every registered key it meets in a map.

Automatic namespace sidecars support this refinement for scalar Specs. Calls and type annotations use the refined type. Clojure Spec validation and conformation retain the source definition.

### 2.3 Destructuring — a check, not a source

When a parameter's type is declared, destructuring is **checked** against it:

```clojure
(defn display-name
  {:t/sig '[::patient :-> string?]}
  [{:patient/keys [name birthDate]}]
;;                      ~~~~~~~~~ TSP2339: :patient/birthDate is not a key of ::patient.
;;                                Did you mean :patient/birth_date?
  name)
```

When no type is declared (a private function), destructuring establishes a **local lower bound**: “this function needs these keys.” It is checked at call sites **in the same ns** and does not propagate further:

```clojure
(defn- label [{:patient/keys [id name]}] (str id " " name))
;; inferred: [(s/keys :opt [:patient/id :patient/name]) :-> string?]
```

In strict mode, a qualified key with no declared type produces `TSP2304: no type for :patient/birthDate`. This catches typos even without a declared type.

An unqualified key (`{:keys [id]}`) gets its type only from a declared `s/keys :req-un`. Without a declaration, its type is `t/unknown`.

With `s/map-of` or a map literal, `:strs`, `:syms` and explicit bindings such as `{label "label"}` read the type of the selected value. `:or` applies to absent keys, including a `nil` input. A stored `nil` remains `nil`. [F113](../features/F113-destructuring.md)

### 2.4 `:keys!` and other Clojure 1.13 directives

`:keys!`, `:req!`, `:select`, `:excess`, `:missing`, and `:all` are **code**: they change behavior (`req!` throws an exception). The table describes the proposed checker rules for Clojure 1.13.

| Directive | Type |
|---|---|
| `:keys! [a]` | the key is required in the input. Any nested `!` makes the **entire path** to it required and non-nil (`req!` on nil throws). The value has its spec type; nil remains if the spec allows it |
| `:keys [a]` | value is `T \| nil`; a parameter using only `:keys` has type `(s/nilable map?)` |
| `:or {a d}` | `T \| typeof(d)`, but an explicit `{:a nil}` yields `nil`; `:or` on a `!` key is a Clojure compilation error, which Typespec also reports |
| `[a & :b :c]` | `:b :c` participate in checks without creating bindings; they are also required in `:keys!` |
| `:select s` | `(t/pick (merge defaults Arg) ks)`, recursively through nested forms; `\| nil` if Arg is nilable; record → plain map |
| `:excess e` | recursive remainder: unmentioned keys plus nested `{:k nested-excess}`, `\| nil` |
| `:missing m` | `!` keys become optional for the caller; bindings are `T \| nil`; narrowed after `(when-not m ...)` |
| `:all a` | `(merge defaults Arg)`, with the argument taking precedence |
| `(selector f)` | one directive → its type; multiple directives → `{:select .. :excess ..}` without nil values |
| `[& {:keys! [a]}]` | required keyword arguments |

Clojure 1.12.4 is pinned in `deps.edn` and used by the runtime tests. Validation of the proposed rules requires a separate Clojure 1.13 pin and comparison with that version's `destructure`.


---

## 3. Type system

- **Maps are structural.** `(s/keys :req [:a])` accepts a map with any additional keys. **Reading** a key absent from both the type and the declared key types is an error (`TSP2339`). Reading from `nil` yields `T | nil`.
- A **fresh literal** `{...}` in a call is checked for extra keys **only against the declared type**. An extra qualified key without a declared type is an error; a key that looks like a typo produces an error with Did you mean.
- **`t/exact`** forbids extra keys everywhere.
- **Map operations.** `select-keys` projects known keyword and string keys, including a list declared with `s/tuple`. `get-in` supports paths with known positions, including a path passed as `s/tuple`. It handles computed keys into `s/map-of` and finite sets of known keys or indices. It uses the default when the path may be absent and preserves `nil` stored at the final key. `assoc-in` and `update-in` track keyword and string paths, including computed keys into `s/map-of`. [Supported paths](../features/F312-literal-map-paths.md)
- **Fixed vector positions.** `s/tuple` checks length and element order. Vector literals supply positional types for destructuring and constant indices. `nth` also uses finite sets of indices inferred from Spec or branches. [Supported operations](../features/F331-fixed-vector-positions.md)
- **`apply` with a fixed tail.** Arguments before the final sequence and its known positions form one checked call. [Supported tails](../features/F411-apply-fixed-tail.md)
- **Generics** with explicit binders and constraints:
  ```clojure
  {:t/sig '(t/all [a (r :< :fhir/resource)] [(s/coll-of r) (t/fn [r :-> a]) :-> (s/coll-of a)])}
  ```
  Immutable collections are covariant; `atom`, `volatile`, arrays, and channels are invariant.
- **Function composition.** `comp` checks each unary link from right to left and preserves the rightmost input arities. `partial` checks the captured arguments and retains the remaining positional arities. [Supported signatures and examples](../features/F233-function-composition.md)
- **Transducers in `into`.** An inline `comp` passes element types through its `map` and `filter` stages from left to right. [Supported forms](../features/F235-transducer-composition.md)
- **Literals.** `let` preserves existing literal types. `#_(t/const)` preserves the literal element types of nested map, vector and set literals. `#_(t/satisfies T)` checks the inferred type against `T` and keeps the inferred type. [Supported contracts and examples](../features/F280-literal-preservation.md)
- **Narrowing** after `if`/`when`/`cond`/`case`/`when-let`, `some?`/`nil?`/type predicates/`instance?`/`=` with a literal/`contains?` on a map. For a function with one positional parameter, the checker can infer independent truthy and falsy facts from its body. An explicit `{:t/guard '{:type ::patient :mode :checked}}` requires a truthy proof. Add `:two-sided true` to require a falsy proof. The trusted form `{:t/guard '::patient}` supplies a truthy fact and is counted once per declaration in the trust budget. `filter`, `filterv` and `take-while` narrow elements using the truthy fact. `remove` uses the falsy fact.
- **Tagged conformation.** `s/conform` of a known `s/or` yields tagged entries or `:clojure.spec.alpha/invalid`. After checking `s/invalid?`, destructure the entry and use `case` on its tag to narrow the payload. The `contracts` command adds a `conform` field to referenced tagged specs. [Supported specs and example](../features/F261-spec-conform.md)
- **Exhaustiveness**: `case` over literal unions, `cond`/`condp` using `=` on a single variable, and `defmulti` with closed dispatch (`{:t/closed true}`). A `cond` without `:else` yields `T | nil`; this is not an error.
- **nil-punning**: `(first nil)` → `nil`, `(seq x)` narrows to a non-empty collection, `(:k x)` on `t/unknown` produces a “narrow first” error.
- **Collection length.** Literal `:min-count` and `:max-count` bounds participate in assignability. `:count` is exact for Spec vector and set kinds. A successful `seq` or a false `empty?` guarantees a first position. Its element type can still include `nil`. Direct `partition-all` calls preserve nested group types. Direct `interpose` calls propagate length bounds and include the separator type when there can be at least two input elements. Direct `concat` calls combine element types and sum known length bounds. Comparing `count` with an integer literal using `=`, `not=`, `<`, `<=`, `>` or `>=` narrows length in both branches. [Length and positions](../features/F330-tuples-and-nonempty.md)
- **Exceptions and assertions.** `throw` checks a `Throwable | nil` operand and yields `t/never`. A `finally` without a normal exit makes the whole `try` yield `t/never`. `assert` checks its condition and reachable failure message. Subsequent types account for compilation with assertions disabled. [F420](../features/F420-control-flow.md)
- **String keys** and **map tails**: `t/keys-str` and `t/keys ... :rest` from section 1.

### Clojure specifics

| Construct | Rule |
|---|---|
| `slurp`, `spit` | check the minimum arity and infer `string?` and `nil?` respectively. Sources, targets, and options remain open to `IOFactory` extensions. |
| `alength` | checks JVM array arguments and returns the known literal length or `int?`. Array hints such as `^bytes` and `^objects` carry their JVM types. |
| `byte-array`, `object-array`, other primitive array constructors | infer the concrete JVM array class and check arity and known invalid size arguments. |
| `make-array` | infers the array class and rank from a class literal, a primitive wrapper's `TYPE` field or literal `Class/forName`. Checks size types, known negative or overflowing dimensions and the JVM rank limit. |
| `(into-array Class values)` | expects a JVM `Class` as the component and infers the array class when the component is known. Reference arrays accept `nil` and values assignable to the component, including the actual boxed class of numeric elements. Checks known primitive values using Clojure's checked casts for `byte`, `short`, `int`, `char`, and `float`, and JVM unboxing and widening for `long`, `double`, and `boolean`. |
| `(into-array values)` | uses the known runtime class of the first value and checks later values against it. An empty input or a first value of `nil` produces `Object[]`. An unknown component keeps the covariant `Object[]` type, with the length when known. Both arities accept `nil`, JVM arrays, `Seqable`, `Iterable`, `CharSequence`, and `Map` as sources. |
| `to-array` | preserves the component class and length of an existing reference array. Converts primitive arrays, strings, maps, and iterables to `Object[]`, and converts `nil` to an empty `Object[]`. |
| `to-array-2d` | checks an outer Java `Collection` and converts its rows using the `to-array` rules. Returns `Object[][]` with the known outer length when available. |
| `aget` | uses the JVM component type at each index and checks known index bounds. Reference elements may be `nil`. JVM descriptor hints such as `^"[[I"` preserve the array type. |
| `aset` | checks known index bounds and reference or primitive components. A widened local hint preserves the component inferred from the initializer. The three-argument primitive form returns the component type, while the multi-index form returns the input value's type. Uncertain JVM overloads receive a diagnostic. |
| `aclone` | checks the input and preserves the JVM class of the shallow copy, including a more precise component inferred through a widened hint. |
| `amap` | checks the body as a write into a clone with the input array's JVM class. The body sees a JVM `long` index and the clone binding. |
| `areduce` | uses the initial value on a known empty array and checks a known one-element array at index `0`. For longer or unknown lengths it joins the initial accumulator with values reached on later iterations. |
| `aset-boolean`, `aset-byte`, `aset-char`, `aset-short`, `aset-int`, `aset-long`, `aset-float`, `aset-double` | check the primitive component using JVM widening rules, validate index types, known bounds and value coercion, and return the type of the original value. |
| `defrecord R [a b]` | nominal class + fields + open extra keys; `assoc` preserves `R`, `dissoc` of a field yields a map |
| `defprotocol` | method `s/fdef` contracts check `reify`, `extend-type`, `extend-protocol`, and literal `extend` method maps across namespaces. `extend-protocol` and `extend` allow partial implementations. [F430](../features/F430-protocols.md) |
| `defmulti` / `defmethod` | the shared `s/fdef` checks calls and method bodies across namespaces. String dispatch narrows by a required tag. `class` and `(comp class :key)` refine an argument or a field using JVM inheritance. [F440](../features/F440-multimethods.md) |
| `reduce-kv` | checks the accumulator, key and value against the reducer's signature. Key and value types come from `s/map-of`, known map entries or a vector's index and element types. An empty input or `nil` returns the initial accumulator. [F230](../features/F230-generics-and-hof.md) |
| `group-by` | checks the key function and infers non-empty vector values. A lookup can return `nil` when the key is absent. [F330](../features/F330-tuples-and-nonempty.md) |
| `keys`, `vals` | preserve key and value types from `s/map-of` and maps whose entries are known. An empty input returns `nil`. [F310](../features/F310-maps-and-destructuring.md) |
| `get` with a computed key | uses the `s/map-of` value type when the key type can match. A missing key returns the supplied default or `nil`. [F310](../features/F310-maps-and-destructuring.md) |
| `get` with a known string key | reads the field type and uses the default for absence. A present `nil` remains `nil`. [F310](../features/F310-maps-and-destructuring.md) |
| `assoc`, `dissoc` with literal string keys | preserve the types of sibling fields and track which fields were added or removed. [F310](../features/F310-maps-and-destructuring.md) |
| `get` on a vector | uses fixed positions and bounds for known integer indices. A computed index uses the element type and includes the default or `nil` if the position may be absent. [F331](../features/F331-fixed-vector-positions.md) |
| `sort`, `sort-by` | preserve the input element type and known length bounds in the sorted sequence, including calls with an explicit comparator. `sort-by` checks the key function. [F330](../features/F330-tuples-and-nonempty.md) |
| `reverse` | preserves the element type and known length bounds. Fixed positions retain their types in reverse order. [F330](../features/F330-tuples-and-nonempty.md) |
| `(into vector source)` | adds the length bounds of the target vector and the source. [F330](../features/F330-tuples-and-nonempty.md) |
| `vec` | converts the source to a vector while preserving length bounds and the types of known positions. [F330](../features/F330-tuples-and-nonempty.md) |
| `conj` on a vector | grows both known length bounds by the number of appended values and preserves fixed positions. [F330](../features/F330-tuples-and-nonempty.md) |
| `pop` on a vector | removes the last element, preserving the types of positions in the remaining prefix. A known empty alternative triggers `TSP330-02`. [F330](../features/F330-tuples-and-nonempty.md) |
| `peek` on a vector | reads the final position when known. An empty vector returns `nil`. [F330](../features/F330-tuples-and-nonempty.md) |
| `last` | uses the final position's type when known. A positive lower length bound guarantees that the last element exists. [F330](../features/F330-tuples-and-nonempty.md) |
| `drop-last` | subtracts a known non-negative integral drop count from the length bounds, with a floor of zero. The one-argument form drops one element. Fixed positions in the remaining prefix retain their types. [F330](../features/F330-tuples-and-nonempty.md) |
| `butlast` | removes the final position and preserves the remaining length bounds and fixed positions. Inputs shorter than two elements return `nil`. [F330](../features/F330-tuples-and-nonempty.md) |
| `map`, `mapv`, `pmap` | check the callback against input element types and use the shortest input's length for the result. `map` and `pmap` return a sequence. `mapv` returns a vector. [F330](../features/F330-tuples-and-nonempty.md) |
| `doall` | returns the input collection with its original type, including its bounds and known positions. [F330](../features/F330-tuples-and-nonempty.md) |
| `filter`, `filterv`, `remove` | narrow the output element type using a checked predicate and preserve the input's upper length bound. The result can be empty. [F330](../features/F330-tuples-and-nonempty.md) |
| `(map-indexed f coll)` | checks `f` with an `int?` index and the input element type. The inferred sequence carries the callback's result type and the input's length bounds. [F330](../features/F330-tuples-and-nonempty.md) |
| `atom` | `(t/atom T)` is invariant in `T`. Both `@` and `deref` read `T`. `reset!`, `reset-vals!`, and `compare-and-set!` check the new value. `swap!` and `swap-vals!` check the callback. The `*-vals!` forms return a typed `[old new]` pair. Bind a local snapshot to narrow one read. [F340](../features/F340-mutation-and-variance.md) |
| `core.async` | `(t/chan T)`; `<!` → `T \| nil`; `go`/`go-loop` have built-in rules |
| `binding`, `eval`, `resolve` | `t/unknown` |

### Macros

Typespec checks macros through these sources of information:

| Way | When |
|---|---|
| built-in rule | `clojure.core` and core.async macros (`let`, `fn`, `for`, `doseq`, `->`, `cond->`, `go`, `with-open`, …); errors are reported in terms of the original form |
| source Spec check | a fixed syntax-quoted `s/conform` guard rejects invalid input and forwards the original arguments to a known function. The original Spec checks the argument at macro call sites. [F610](../features/F610-macro-contracts.md) |
| `:lint-as` | the macro has the shape of a known one: `{my.app/defhandler clojure.core/defn}` |
| hook | a small function (run in SCI, not on the project classpath) that rewrites the form into plain Clojure |
| `:t/macro` in externs | the macro behaves like a typed function |

`with-open` checks that each known resource exposes a public instance
`close()` and reports problems at the initializer. Explicitly nilable
resources report `TSP2531`. With `--strict`, opaque resource types report
`TSP210-01`. [F420](../features/F420-control-flow.md)

Existing `clj-kondo` configuration (`:lint-as`, hooks, `clj-kondo.exports/` in jars) is reused as is. An unknown macro gives `TSP7031`; its body is not checked and its value is `t/unknown`. With `:macros {:expand true}` unknown macros are expanded in a separate worker process without network access, and the expansion is checked; macro code is then trusted code.

`cond->` and `cond->>` check each reachable step and combine the accumulator types from executed and skipped steps. [Examples](../features/F611-conditional-threading.md)

`time`, `lazy-seq` and `future` check their bodies and report diagnostics at the original expressions. [Wrapper types](../features/F612-core-wrapper-bodies.md)

---

## 4. Type hints and Java types

Clojure on the JVM already has a type system — Java's. Typespec uses it fully instead of hiding it.

### 4.1 Hints are types

```clojure
(defn slug ^String [^String title ^long max]          ; hints = signature, no t/sig needed
  (subs (.toLowerCase title) 0 (min max (.length title))))

(defn parse-ts ^java.time.Instant [^CharSequence s] (java.time.Instant/parse s))

(map ^[String] String/.trim lines)                     ; Clojure 1.12 param-tags: exact overload
```

- A hinted parameter or return has that type. Hints count as a signature: a function with hints on all parameters and the return value needs no `t/sig`.
- Class names are part of the type language: `{:t/sig '[String long :-> (s/nilable java.time.Instant)]}`, `(s/coll-of java.util.UUID)`, `(t/class java.util.List String)` for Java generics.
- `t/class` accepts concrete reference class names as type arguments for supported Java collection interfaces, including `List` and `Map`. Explicit arguments are invariant. A raw or wildcard source yields an incomplete compatibility check.
- `^String` allows nil (the compiler allows it) — the type is the **platform type** `(t/platform String)`, as in Kotlin's `String!`: method calls are allowed, nil flows are counted in coverage. With `:strict-nil` it becomes `String | nil`, and `(.length s)` requires narrowing. Primitives `^long`/`^double` are never nil.
- Strict nil checks also apply to platform values stored in maps, tuples and collections. The same value can satisfy a non-nil contract after a local guard such as `when-let` or `some?`. [Nil and platform types](../features/F320-nil-and-platform.md)
- `t/sig` and hints must agree: `^long` in the code and `string?` in the signature give `TSP2322`.

### 4.2 The type checker checks hints

| Check | Example | Code |
|---|---|---|
| hint contradicts the inferred type — a `ClassCastException` caught before running | `(let [^String s (count xs)] ...)` | `TSP2322` |
| return hint on the name instead of the arg vector (breaks callers) | `(defn ^long f [x] ...)` | `TSP7021` |
| reflection: the class is unknown | `(.getName x)` with `x : t/unknown` | `TSP7020` |
| reflection: the class is known, but the compiler does not see it | `x` is proven `File`, no hint | `TSP7023` + fix |
| ambiguous overload for the given types | `(.write w x)` with `x : Object` | `TSP7022` |
| boxed math on a hot path | `(+ a b)` with `a : Long` boxed | `TSP7024` (opt-in) |
| primitive hints on more than 4 arguments | `(fn [^long a ^long b ^long c ^long d ^long e])` | `TSP7025` |
| useless hint: the type is already known to the compiler | `^String (str x)` | `TSP7026` (hint) |

**Hint fixes.** Because the type checker knows types the compiler does not see, `fix` can insert hints that remove reflection. Hints are inserted only by an explicit `fix`, never by `check` or `annotate`. A fix is `safe` when exactly one overload matches the proven type and it is the same one reflection would pick. Otherwise it is `review`. This is the main everyday win: `*warn-on-reflection*` warnings turn into automatic, proven fixes.

### 4.3 Java types from bytecode

- **Classes, interfaces, inheritance**: subtyping follows Java (`ArrayList <: List <: Collection`), and Clojure collections are Java collections too (`IPersistentVector <: java.util.List`).
- **Methods, constructors, static fields, varargs**: arity and argument types are checked; overload resolution follows the Clojure compiler's rules.
- **Java constructors.** `(Class. ...)` and `(new Class ...)` check arity and arguments against public signatures and preserve the constructed type. [F520](../features/F520-java-overloads.md)
- **Public static fields.** `Class/FIELD` uses the declared JVM type. Reference fields have platform types, and primitive fields retain their JVM class for array checks. [F510](../features/F510-jvm-contracts.md)
- **Public instance fields.** `(.-field receiver)` checks the receiver and uses the field's declared JVM type. `(.field receiver)` prefers a zero-argument method and reads the field if there is none. [F520](../features/F520-java-overloads.md)
- **Full dot forms.** `(. receiver member args...)` and `(. receiver (member args...))` use the same JVM overload checks. A bare name with zero arguments can resolve to a field, and a parenthesized member always calls a method. [F520](../features/F520-java-overloads.md)
- **Java field assignment.** `set!` checks field writability and value compatibility and returns the original value type. [F340](../features/F340-mutation-and-variance.md)
- **Java varargs in Clojure 1.12.4.** The trailing JVM array is one argument. For example, `(String/format "%s" (into-array String ["text"]))` type-checks, and a vector in that position gives `TSP2345`. [F520](../features/F520-java-overloads.md)
- **Java overload applicability.** When every overload of the given arity rejects an argument, Typespec reports `TSP2345`. If the rejected positions differ, the diagnostic points to the call and lists the closest signatures. [F520](../features/F520-java-overloads.md)
- **Inherited generic returns.** When a concrete receiver binds a superclass or interface type variable, Typespec uses its known nominal class as the method result. Raw receivers and unresolved variables retain the erased return. [F530 scope](../features/F530-java-generics-nullability.md)
- **Nullability**: JSpecify, JetBrains, jakarta, Android `@Nullable`/`@NonNull`, and `@NullMarked` packages. Without annotations, results are platform types (section 4.1).
- **`instance?`, `cond->` and `case` on classes** narrow types; `(instance? Long x)` narrows to `Long`.
- **`reify`, `proxy`, `deftype`, `defrecord` implementing interfaces**: method signatures are checked against the interface.
- **Functional interfaces** (Clojure 1.12): a Clojure fn passed where `java.util.function.Function` is expected is checked as `(t/fn [A :-> B])`.
- **Arrays** — use hints such as `^bytes` and `^"[Ljava.lang.String;"` with `aget` and `aset`.
- **Checked exceptions** are not tracked: Clojure does not have them.

Java declarations need no externs: the bytecode on the classpath is the `.d.ts`. Externs are only for nullability overrides, e.g. `{java.util.Map/get [K :-> (s/nilable V)]}`.

---

## 5. Third-party libraries — externs

```clojure
;; typespec/externs/next.jdbc@1.3.939.edn — data only, not code
{next.jdbc/get-datasource ([string? :-> :next.jdbc/datasource]
                           [map? :-> :next.jdbc/datasource])
 next.jdbc/execute-one!   [:next.jdbc/datasource :next.jdbc/sql-params :-> (s/nilable :next.jdbc/row)]
 :types {:next.jdbc/datasource (t/opaque javax.sql.DataSource)
         :next.jdbc/sql-params (s/cat :sql string? :params (s/* any?))
         :next.jdbc/row        (s/map-of keyword? any?)}}
```

- Externs are **EDN**, not Clojure. They are not loaded as code, executed, or included at runtime.
- The version is part of the filename; a mismatch with `deps.edn` produces a warning.
- Lookup order: local externs → `typespec.exports/` bundled in the library jar (written by `typespec emit`, the analog of `.d.ts`) → `s/fdef` from library source → shared `typespec-externs` repository → `t/unknown`.
- `typespec extern next.jdbc` produces an agent-generated draft based on arglists, docstrings, source, and tests. `--verify` runs the library's tests with `instrument` and `:ret` checking. This is **sample-based** validation, not proof.

---

## 6. Escape hatches and trust

Every escape hatch is a `#_` directive placed before the expression. Clojure discards it; Typespec's parser sees it. Nothing is added at runtime, and no library is required.

```clojure
#_(t/ignore "AIDBOX-123: legacy") (legacy-call x)   ; silence errors in the next form
#_(t/ignore TSP2345 "Library accepts this input") (legacy-call x)
#_(t/cast ::patient) row                            ; trust me: row is ::patient
#_(t/any "dynamic plugin api") (load-plugin id)     ; opt out, with a reason
```

A reason string is required for `ignore` and `any`. An `ignore` with a code suppresses only that diagnostic within the following form. An unused `ignore` produces `TSP2578`. Use `:levels {TSP2345 :off}` to disable one diagnostic across the configured paths. File selection is controlled by `:paths` or the CLI paths. There is no source-level directive to skip an entire file.

`#_(t/const) [:active :pending]` preserves literal element types.
`#_(t/satisfies ::patient) patient` checks compatibility and preserves the
type of `patient`. These directives add no trust entries.

**Trust budget.** CI fails if a PR increases the number of `any`, `cast`, `ignore`, trusted guards or platform types, or weakens a type. Weakening means adding `nilable`, removing a `:req`, changing `:keys!` → `:keys`, or replacing a signature with `any?`.

---

## 7. Configuration

```clojure
;; typespec.edn
{:paths        ["src"]
 :clojure      "1.13.0-alpha11"     ; destructuring semantics
 :types        "typespec/types.edn"
 :signatures   :inline              ; :sidecar = annotate writes signatures to types.edn, source untouched
 :externs      ["typespec/externs"]
 :strict       true                 ; public fns need signatures, a key without a type is an error, no implicit unknown
 :strict-nil   false                ; true: platform types (^String, Java results) become T | nil
 :macros       {:lint-as {my.app/defhandler clojure.core/defn}   ; clj-kondo style
                :hooks   "typespec/hooks"                        ; SCI functions that rewrite a form
                :expand  false}                                  ; true: expand unknown macros in a sandboxed worker
 :levels       {TSP7020 :off, TSP7031 :warning}                  ; per-code severity
 :suppress-warnings {TSP210-01 #{:unknown}}
 :baseline     ".typespec/baseline.edn"} ; existing errors do not block; new ones do
```

Use `:suppress-warnings` to hide warnings by diagnostic code and reason.
Every reason on a warning must appear in the rule's set. Use `:all` to
hide every warning for a code, including warnings without a reason.
The filter uses the severity after `:levels`, so `--strict` errors stay
visible. The text summary and JSON field `suppressed-warnings` report how
many warnings the filter hid. Run `typespec check --show-suppressed-warnings`
to bypass this filter for one check.

---

## 8. CLI and JSON for agents

```bash
typespec check src --json            # errors
typespec contracts src --json        # public signatures, specs, and source uses
typespec contracts-diff ../base src --json # check public contracts against a baseline checkout
typespec sig app.patients            # inferred and declared ns signatures
typespec type-at src/app/p.clj:14:9  # expression type (hover)
typespec annotate app.patients       # draft t/sig and types.edn — data only, no behavior changes
typespec fix --risk safe             # safe autofixes only
typespec coverage --trust            # proven types, gaps, budget
typespec order                       # annotation order: bottom-up through the ns graph
```

`contracts-diff` checks public callable contracts and named `s/or` tags
between two source roots. A breaking change exits with status 1.
Inconclusive comparisons are reported in `changes`. The report includes
declarations, known uses, and paths through referenced specs.
[Compatibility rules and exit statuses](../features/F723-public-contract-compatibility.md)

```json
{"version": 1, "id": "e3f1…", "code": "TSP2339", "severity": "error",
 "file": "src/app/patients.clj", "range": {"base": 1, "start": [14, 39], "end": [14, 48]},
 "file_sha": "9ac2…",
 "message": ":patient/birthDate is not a key of ::patient",
 "expected": "(s/keys :req [:patient/id] :opt [:patient/birth_date])",
 "actual": ":patient/birthDate",
 "cause_of": ["a91b…", "c02d…"],
 "related": [{"file": "src/app/specs.clj", "line": 7, "note": "::patient defined here"}],
 "fixes": [{"title": "Rename to :patient/birth_date", "risk": "safe",
            "edits": [{"range": {"start": [14, 39], "end": [14, 48]}, "text": "birth_date"}]}]}
```

- `expected`/`actual` are printed **in the type language from section 1** and can be pasted into `t/sig`.
- `type-path` lists map keys and vector indexes leading to a mismatch in a recursive type or a nested platform-nil mismatch. With an inline literal, the range points to the mismatched value.
- `cause_of` groups cascading errors by root cause. `id` is stable across runs (needed for the baseline).
- `risk` is `safe`, `review`, or `unsafe`. A fix using `any?`, a cast, or type weakening is never `safe`.

**Sources for agents, in order of trust:**

1. FHIR Schema (generating key types for Aidbox resources);
2. existing spec and malli definitions;
3. test traces (recorded actual values → draft);
4. code and docstrings.

**Agent loop:** `order` → `annotate` → `check --json` → edit types or code → repeat. Bug fixes and `:keys` → `:keys!` changes go in a separate PR.

---

## 9. Optional extensions (ideas from OCaml / F#)

The foundation is **TypeScript**, and we stick to its ideas as much as possible. The ideas below are **optional** extensions. Each one is enabled by a flag in `typespec.edn` and is mapped to its closest TS counterpart, so we stay within the TS model.

| Idea | From | Closest in TS | Flag |
|---|---|---|---|
| Types from external schemas | F# type providers | `.d.ts` codegen (openapi-typescript) | `:providers` |
| Value tags | F# units of measure, OCaml phantom types | branded types `string & {__brand: "PatientId"}` | `:brands` |
| Open maps with a row tail | OCaml row polymorphism | generic `T extends {id: string}` → `T` | `:rows` |
| Counterexample for a missing case | OCaml exhaustiveness | `never` check in `switch` | `:exhaustive-examples` |
| Error-tolerant analysis for IDEs | OCaml Merlin | tsserver | — (part of LSP) |

**Type providers.** Key types are generated at check time from FHIR Schema, a DB schema, OpenAPI or sample JSON. The output lives in the cache and is not committed:

```clojure
{:providers [{:kind :fhir-schema :package "hl7.fhir.r4.core@4.0.1" :ns :fhir}
             {:kind :openapi :file "api/openapi.yaml" :ns :api}]}
```

**Brands.** Set `{:brands true}` in `typespec.edn` to use nominal scalar types in `:t/sig`, extern function signatures and explicit cast directives.

```clojure
(defn assume-patient-id
  {:t/sig '[string? :-> (t/brand string? :patient/id)]}
  [value]
  #_(t/cast (t/brand string? :patient/id)) value)

(defn display-patient-id
  {:t/sig '[(t/brand string? :patient/id) :-> string?]}
  [id] id)

(display-patient-id (assume-patient-id "p-17"))
(display-patient-id "p-17")  ;; TSP2345
```

The tag exists during checking. `t/cast` records a trust escape. A type such as `(t/brand double? :unit/mg)` distinguishes units at a call boundary.

**Row polymorphism.** A function can take a map with the keys it needs and return "the rest" without `any?`. This is what generics with a constraint and `T & {...}` give you in TS:

```clojure
{:t/sig '(t/all [(m :< (s/keys :req [:db/id]))] [m :-> (t/and m (s/keys :req [:db/version]))])}
```

**Counterexample in exhaustiveness errors.** The error shows a concrete missing case: `TSP8001: case is not exhaustive, e.g. "inactive"`, and for nested maps, `{:status "active" :kind nil}`.

**Not adopted:** full Hindley–Milner inference without signatures (contradicts "signatures at boundaries" and works poorly with maps and macros); functors and GADTs (complexity without payoff for Clojure applications).

---

## 10. Diagnostic codes

Numbers match TypeScript only where the meaning matches.

| Code | Meaning |
|---|---|
| `TSP2304` | no type for a qualified key |
| `TSP2305` | the namespace has no such var |
| `TSP2322` | value is not assignable to the declared type (also: hint contradicts the type) |
| `TSP2339` | key does not exist on the type |
| `TSP2345` | argument is not assignable to the parameter |
| `TSP2353` | unknown key in a map literal |
| `TSP2531` | value may be nil |
| `TSP2554` | wrong number of arguments |
| `TSP2578` | unused `t/ignore` |
| `TSP2678` | a `case` clause that can never match |
| `TSP2741` | required key is missing |
| `TSP2790` | two declarations of one signature disagree (`t/sig`, `s/fdef`, sidecar, hints) |
| `TSP250-01` | truthy result does not prove the declared guard type |
| `TSP250-02` | falsy result does not exclude the declared guard type |
| `TSP250-03` | invalid guard declaration or unsupported proof |
| `TSP270-01` | invalid map type operator arity or nonliteral key |
| `TSP270-02` | key is absent from the declared map shape |
| `TSP270-03` | unsupported map shape, conflicting fields, unresolved or cyclic map reference, or resolution limit |
| `TSP280-01` | unsupported or unproven `t/satisfies` contract |
| `TSP280-02` | malformed or conflicting literal directive |
| `TSP295-01` | recursive spec cycle without a structural transition |
| `TSP295-02` | recursive spec lacks a proven finite base |
| `TSP330-01` | collection length does not satisfy the declared bounds or tuple length |
| `TSP330-02` | constant `nth` index may be out of bounds without a default, or `pop` has a known empty vector alternative |
| `TSP410-01` | the length or positions of an `apply` tail could not be verified |
| `TSP430-01` | method or arity conflicts with its protocol declaration |
| `TSP430-02` | an implementation is missing a protocol method or arity |
| `TSP430-03` | a protocol implementation has no `s/fdef` for this arity |
| `TSP2791` | `types.edn` entry is not a subtype of the `s/def` |
| `TSP7010` | strict mode: a public function has no signature |
| `TSP7020`–`TSP7026` | hints and interop (section 4.2) |
| `TSP7031` | unknown macro: describe it with `:lint-as`, a hook or `:t/macro` |
| `TSP721-01` | the root of a declared Var may be unbound at this read |
| `TSP722-01` | incompatible spec declarations share a name across files |
| `TSP8001` | `case` or `condp` is not exhaustive |
| `TSP9001` | form is not a type |
| `TSP9002` | warning: a spec the checker cannot read (a custom predicate), treated as `t/unknown` |
