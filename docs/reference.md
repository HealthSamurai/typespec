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
[:string {:min 2 :max 4}]                          ; string length in UTF-16 code units
(s/merge A B)                                        ; input must satisfy both = intersection of requirements
(s/cat :a A :b B)  (s/alt :a A :b B)                 ; argument lists, as in s/fdef
(s/* T)  (s/+ T)  (s/? T)                            ; repeated and optional arguments
String  long  java.time.Instant                      ; Java classes and primitives
(t/class java.util.List String)                      ; Java generics
String/1  int/2                                      ; JVM array class symbols, with rank
(t/fn [A B :-> R])                                   ; function
(t/all [a (r :< T)] [...])                           ; generics with bounds
(t/all [(r :< (t/direct-protocol app/Named))] [r :-> string?])
(t/associated app/Source r :item)                    ; slot of a nominal or bounded generic receiver
(t/exact (s/keys ...))                               ; no extra keys
(t/and A B)  (t/pick T :k ...)  (t/omit T :k ...)  (t/partial T)  (t/keys-of T)  (t/get T :k)
(t/map-fields T {:old [:new (s/nilable t/field)]} :presence :optional)
(t/template "user/" #{"created" "deleted"})         ; finite string literal union
(t/if-sub Input Bound Yes No)                        ; closed, whole-type assignability
(t/element-of (s/coll-of T))  (t/return-of [A :-> R])
(t/row-assoc r :version int?)  (t/row-dissoc r :temp)
(t/keys-str {"id" string?} :opt {"label" string?})  ; string keys, with optional fields
(t/keys {:req [...]} :rest (s/map-of keyword? any?)) ; known keys + a typed tail
(t/atom T)                                          ; invariant atom with typed contents
(t/volatile T)                                     ; invariant volatile with typed contents
(t/brand string? :patient/id)                        ; optional, see README "Optional extensions"
(t/validated :article/slug)                         ; evidence from a configured Spec
```

In prose below, `T | nil` is shorthand for `(s/nilable T)`.

**Where each form may appear.** Plain spec forms can go in `s/def` and `s/fdef` (real spec, works without Typespec). Use `t/` forms in quoted `{:t/sig '...}`, namespace `.types.edn` sidecars, and externs.

**Map type operators.** `t/pick` and `t/omit` select or drop declared fields and preserve their types and requiredness. `t/partial` makes top-level fields optional and preserves the type of each present value. `t/keys-of` returns the union of declared required and optional keys, or `t/never` for an empty shape. `t/get` gives the type of reading a declared field, adding `nil` for an optional key. Each operand must resolve to one declared map shape. Operators that return maps preserve the operand's open or closed key policy. These operators are supported in `:t/sig` and external EDN declarations.

`t/map-fields` builds an open map shape for each input branch. Each mapping names an output key and can use `t/field` for the source field type and `t/key` for the source key literal. Its presence modes are `:preserve`, `:optional`, and `:required`. `t/template` concatenates finite sets of string literals and produces a literal union. Both operators report unknown operands and expansion limits. [Mapped fields](../features/F271-mapped-types.md) · [String templates](../features/F273-template-literal-types.md)

`t/if-sub` selects a branch from a proved containment or definite mismatch of closed types. A rank-1 generic result can defer the comparison of its bound parameter until each call. Its body must meet every possible result contract. An incomplete comparison raises a diagnostic. `t/element-of` projects a collection or tuple element type. `t/return-of` projects the union of declared return types across the arities of a function. [Conditional and component types](../features/F272-conditional-types.md)

Generic upper bounds can be declared scalar, class, collection, or map types. The body reads properties guaranteed by a bound and keeps the parameter's rigid identity for assignment. Each call solves fresh arguments and checks the bound, including declared key presence and exact shapes. A `t/direct-protocol` bound requires every arity on a statically visible direct implementation. [Generic obligations](../features/F231-generic-obligations.md)

The `:associated-types` setting binds a protocol slot to a type for each registered project class. `t/associated` projects the slot, and `t/associated-source` supplies the corresponding generic bound. Typespec checks registered implementations against the specialized protocol method contract. [Configuration and example](../features/F232-associated-types.md)

`t/row-assoc` and `t/row-dissoc` describe a result derived from a bounded generic map parameter. Operations use literal keyword keys. Calls preserve the argument's other fields, union branches, and typed tail. [Row polymorphism](../features/F311-row-polymorphism.md)

Rules the type checker makes explicit:

- In a Spec declaration, `s/and` narrows comparable scalar types from its initial value-preserving predicates and can retain a following `s/keys` or `s/tuple` input shape. For example, `(s/and number? int?)` accepts integers. Refinements such as positivity and predicates after a conformer may remain unchecked. Enable `TSP112-01` in `:levels` to show partially modeled conjunctions and `TSP112-03` to show opaque conformers or unchecked `:fn` relations. Coverage records these gaps even when the lints are disabled.
- Unary Spec predicates can express literal membership with `#(contains? #{:get :post} %)` or alternatives such as `#(or (list? %) (vector? %))`. The checker extracts these types from source and uses them in enclosing map and function contracts. [F112](../features/F112-spec.md)
- A form outside the grammar produces `TSP9001 not a type`, not a silent `any?`.
- Named specs can describe recursive maps and collections. For example, `(s/def :fhir/extension (s/keys :opt-un [:fhir/extension]))` describes a recursive map with an optional child. Ordinary project checks retain the field and index path to a nested mismatch. [Recursive types](../features/F295-recursive-types.md)
- `t/keys-str` accepts `:closed true` to prohibit extra keys. Otherwise extra string keys are permitted, with `:rest T` to constrain their values. [Schema providers](../features/F150-schema-providers.md)
- `t/keys` accepts the four field groups from `s/keys` and an `s/map-of` tail. Declared fields use their own Spec types. The key and value types of the tail apply to every extra entry. [Map types](../features/F310-maps-and-destructuring.md)

---

## 2. Where types come from

| What | Source | Where it is written |
|---|---|---|
| value of key `:ns/k` | `(s/def :ns/k T)`, or an entry in a namespace `.types.edn` sidecar | alongside domain code (`specs.clj`), or type-only in EDN |
| entity shape | `(s/def ::patient (s/keys ...))` | same place |
| public function signature | `s/fdef`, or type hints on every parameter and the result, or `{:t/sig '[...]}` in the `defn` attr-map | next to the function |
| parameter types without a signature | `:pre` conditions: `(string? x)`, `(s/valid? ::spec x)` | in the function |
| return type without a signature | inferred from the body | — |
| Java classes and methods | bytecode on the classpath | — |
| private function signature | not required; inferred locally | — |
| local values | inference | — |
| third-party libraries | externs | `typespec/externs/` |
| decoded JSON objects and values | pinned JSON Schema | `:schema-provider` in `typespec.edn` |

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

The checker reads `s/fdef` from source. When a function has both `t/sig` and `s/fdef`, it compares their arities and types after resolving supported aliases. A proven difference produces `TSP2790`, with both declaration locations and the differing slot when available in JSON. The checker continues with the inline signature. Enable `TSP110-01` in `:levels` to report inconclusive comparisons and `TSP110-02` to report recognized preconditions that may reject some declared inputs.

In `s/fdef` and `s/fspec`, finite `s/alt` branches describe alternative argument lists. A trailing `s/+` requires at least one argument of its element type. An `apply` with a statically known tail uses the same arity checks as a direct call. Unsupported argument regexes report `TSP9002`. [Supported forms and limits](../features/F412-spec-regex-arities.md)

Keys from other namespaces are written with an alias; `(:require [app.patient :as-alias patient])` gives the alias without loading the namespace.
Leading calls to core `require` and `use` with quoted library specs establish
aliases and refers before the rest of the file is checked. Leading core
`alias` and `refer` calls also contribute bindings when their arguments are
literal. In transitive strict mode, `refer` links the referred namespace
into the dependency closure.

Namespace `:refer :all` and `:use` resolve public Vars visible in project
sources and the standard library catalogue. The checker applies `:only`,
`:exclude`, and `:rename` filters according to the namespace clause.

Typespec uses recognized `:pre` conditions to infer unannotated inputs and refine values in the function body. An explicit parameter contract governs calls. A condition that cannot accept any value of the declared type produces `TSP114-02` with the declaration location in JSON. Enable `:levels {TSP114-03 :warning}` to report conditions whose full constraints are outside static analysis. The application compiler's `*assert*` setting controls execution of those assertions. [Preconditions](../features/F114-preconditions.md)

Why not `^{:t ...}` on parameters? Metadata on a map-shaped parameter is lost during `fn` expansion, while unquoted metadata in an attr-map is evaluated. One quoted signature per function means one place, with no exceptions.

### 2.2 Namespace sidecars for type-only declarations

```clojure
;; src/app/legacy.types.edn, alongside src/app/legacy.clj
{:patient/id      (t/brand string? :patient/id)       ; refines (s/def :patient/id string?)
 :app/handler     (t/fn [:ring/request :-> :ring/response])
 :legacy/row      (s/map-of keyword? any?)            ; a key that has no s/def at all
 app.legacy/run   [:legacy/row :-> any?]}             ; a symbol = signature of a var (sidecar)
```

Keywords declare key types and symbols declare Var signatures. A sidecar
keeps signatures outside source files. If a Var also has `t/sig`, the
two declarations must agree (`TSP2790`).

`typespec check` discovers `src/app/text.types.edn` beside a checked `src/app/text.clj` or `.cljc` file. Var keys belong to the namespace declared in that source. The checker applies their signatures to the source bodies and to calls from other namespaces.

A key can have an `s/def`, a sidecar declaration, or both. Typespec checks
that a sidecar declaration is a subtype of the matching Spec (`TSP2791`).
Clojure Spec can use `s/def` to validate keys at runtime.

Automatic namespace sidecars check refinements of resolved scalar and supported structural Specs. Calls and type annotations use the refined type. Clojure Spec validation and conformation retain the source definition.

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

Set `:clojure "1.12.4"` to validate binding syntax for Clojure 1.12. Set `:clojure "1.13.0-alpha11"` to enable the checked alpha11 forms and lexical scope for defaults. These directives also affect runtime behavior.

| Directive | Type |
|---|---|
| `:keys! [a]`, `:req! {a :key}` | presence is required unless a `:missing` handler applies. The value retains `nil` when the field type allows it |
| `:keys [a]` | value is `T \| nil`; a parameter using only `:keys` has type `(s/nilable map?)` |
| `:or {a d}` | `T \| typeof(d)`, but an explicit `{:a nil}` yields `nil`; `:or` on a `!` key is a Clojure compilation error, which Typespec also reports |
| `[a & :b :c]` | `:b :c` participate in checks without creating bindings; they are also required in `:keys!` |
| `:select s` | for a flat pattern, projects the selected keys after applying defaults |
| `:excess e` | for a flat pattern, the remaining keys or `nil` if there are none |
| `:missing m` | absent required keys or `nil`. A key's presence does not exclude a stored `nil` |
| `:all a` | for a flat pattern, merges defaults into the argument, with present values taking precedence |
| `[& {:keys! [a]}]` | required keyword arguments |

Clojure 1.12.4 remains pinned in `deps.edn`. The explicit alpha11 dialect was compared with its runtime. Computed and nested summary forms can produce incomplete coverage. JSON diagnostics can include a `binding-path` to the field or zero-based sequence index that supplied a nullable local. For example, when `[_ minutes]` reads a sequence that may have only one item, `TSP2531` can link back to `minutes` in the binding vector and report `[1]` as the path. This also works for Java receivers and arguments that must be non-null.

When a local receives a nullable call result, a related location can point
to the call. For example, in `(let [n (parse-long s) size n] (inc size))`,
the note points to `(parse-long s)`. A direct alias keeps that location.
A new binding of the same name has its own location.

For `clojure.string/replace` and `replace-first` with a regex of known
capture count, `TSP2345` checks literal replacement strings for invalid
numeric references, malformed dollar references and dangling backslashes.
For example, `(str/replace s #"(a)" "$2")` throws if the pattern matches.
`$0` denotes the entire match. With one capture, `$10` means the first
capture followed by a zero. The checker skips escaped dollars and does
not resolve named capture references. String patterns use literal replacements.

For a successful regex match, Typespec recognizes simple decimal captures
such as `([0-9]{4})` and `(\d{1,2})`. A required capture with one to
eighteen ASCII digits always fits in a signed 64-bit integer. An optional
group can still be absent, and a run of nineteen digits can overflow.
A single leading sign is allowed, as in `([+-]?\d{1,18})`. For
`parse-double`, a match of `-?\d+` also rules out a nil result, though
very large values can become infinite.

With an `int?` guard, `(parse-long (str n))` always returns an integer.
An `integer?` guard alone allows arbitrary precision integers that can
exceed the signed 64-bit range.

```clojure
(when-let [[_ year] (re-find #"year=([0-9]{4})" text)]
  (inc (parse-long year)))

(when-let [[_ id] (re-find #"id=([0-9]+)" text)]
  (when-some [n (parse-long id)] n))
```

A successful `re-matches` with a literal pattern such as `#"[0-9]{1,8}"`
also constrains the original string in the guarded branch. With `re-find`,
only the matched substring carries this guarantee.

For a local Java `Matcher`, a truthy `(.group m 1)` also protects an
immediate read of that same group in `if`, `when`, or a conditional
threading step. This assumes the matcher and its input stay unchanged
between the two reads. The check follows literal group numbers or names
through simple eager calls, as in the following example.

```clojure
(cond-> [] (.group m 1) (conj (str/trim (.group m 1))))
```

An intervening call such as `(.find m)` can change the match. Use
`(when-some [text (.group m 1)] ...)` to keep a snapshot for later use.

For a fresh matcher created in the final binding of a `let`, an immediate
successful `.find`, `.matches` or `.lookingAt` also proves that required
captures participated. For example, the argument to `parse-long` below
is a string. An optional capture such as `([0-9]+)?` can still yield nil.

```clojure
(let [m (re-matcher #"id=([0-9]+)" text)]
  (when (.find m) (parse-long (.group m 1))))
```

If `(subs text 0 i)` completes in a statement or a `let` initializer,
subsequent forms know that the locals `text` and `i` are non-nil.
Typespec still reports a possibly missing index at the first call.
If a surrounding `catch` can recover, the index may still be nil afterward.

`TSP330-02` flags a `subs` range that cannot succeed. This includes a negative
index, an end before the start, an index beyond the maximum string length,
or an index outside the JVM `int` range. Offsets count UTF-16 code units.
For example, `(subs "😀" 2)` returns the empty string and `(subs "😀" 3)`
always throws. An index that works for some permitted lengths stays unflagged.
The same bounds checks apply to Java String methods `.substring` and
`.subSequence`. For `.charAt` the index must be strictly below the length.
When the string and offsets are known, Typespec can infer the exact slice.
For example, `(subs "id:42" 3)` has type `"42"`.

Both branches of `(if (zero? n) ... ...)` require a non-nil `n`, since
`zero?` throws on nil. The same applies to `pos?`, `neg?` and the local
arguments of `clojure.string` searches such as `starts-with?` and `index-of`.
A failed search can return nil even though its arguments were non-nil.
For a string of at most four UTF-16 code units, `(str/index-of text "x" 3)`
returns 3 or nil. Starting at 4 always yields nil. The empty string also
matches at the end, so `(str/index-of text "" 4)` returns the string length
in this example. A negative starting index makes `last-index-of` return nil.
Predicates such as `int?` and `clojure.string/blank?` accept nil.

For identifiers, `(namespace :plain)` returns nil because the keyword
has no namespace. Calling `namespace` or `name` on nil throws. In
`(if-let [scope (namespace k)] ... (name k))`, both branches therefore
know that `k` is non-nil. Typespec reports a possibly nil `k` at the
original `namespace` call.

For a persistent map and a stable local key, `(some? (get m k))` proves
that `(m k)` and `(get-in m [k])` return a non-nil value in the true
branch. That value can still be `false`. A single-step test such as
`(some? (get-in m [k]))` works the same way. An explicit nil default
keeps this guarantee. A non-nil default in `(some? (get m k 0))` can
make the test succeed even when the key is absent.

The key can also be a keyword field of a persistent map. For example,
after `(contains? m (:id row))`, the lookup `(m (get row :id) :missing)`
cannot select the fallback. The stored value may still be nil. Rebinding
`row` or calling an arbitrary function to compute the key loses this guarantee.

For a vector of stable keys such as strings or integers, the position map
`(zipmap ids (range))` contains every key in `ids`. In a `for` or `doseq`
over `ids`, `(set ids)` or `(set/difference (set ids) removed)`, a lookup
of the iteration variable in that map returns a nonnegative integer.
Duplicate keys keep the last position. A bounded range can run out of
positions, and a union can introduce new keys, so neither gets this guarantee.

For a function whose body is a literal `case`, an earlier comparison
can rule out a returned function with a different arity. For example,
if `(choose op)` selects a binary function only for `:two`, then
`(when-not (= op :two) ((choose op) x))` checks the remaining arms,
including any default. Rebinding `op` loses the exclusion.

When a decoder can return either a vector or a scalar, check the shape
before calling a sequence function. A successful `empty?` call rules out
non-seqable inputs in both branches. The call itself can still throw.

```clojure
(let [errors (decode result)]
  (if (vector? errors)
    (count errors)
    (throw (ex-info "Expected a vector of errors" {}))))
```

In strict nil mode, a related location can point to a type hint such as `^String` on a parameter. A class hint alone allows nil. [Destructuring](../features/F113-destructuring.md)


---

## 3. Type system

- **Maps are structural.** `(s/keys :req [:a])` accepts a map with any additional keys. **Reading** a key absent from both the type and the declared key types is an error (`TSP2339`). Reading from `nil` yields `T | nil`.
- A **fresh literal** `{...}` in a call is checked for extra keys **only against the declared type**. An extra qualified key without a declared type is an error; a key that looks like a typo produces an error with Did you mean.
- **`t/exact`** closes one declared map shape. Known extra keys are rejected in literals and local values. An open source shape without evidence about extra keys is reported as incomplete. [Map shapes](../features/F310-maps-and-destructuring.md)
- **Map operations.** `select-keys` projects known map keys and vector indices, including a list declared with `s/tuple`. For example, `(select-keys [:a nil] [1 2])` produces `{1 nil}`. `get-in` supports paths with known positions, including a path passed as `s/tuple`. It handles computed keys into `s/map-of` and finite sets of known keys or indices. It uses the default when the path may be absent and preserves `nil` stored at the final key. `assoc-in` and `update-in` track keyword and string paths, including computed keys into `s/map-of`. [Supported paths](../features/F312-literal-map-paths.md)
- **Indirect lookups.** Local bindings, `partial` and `apply` with known arguments preserve lookup types for `nth`, `find`, `select-keys` and `get-in`. For example, `((partial nth [1 :x]) 1)` returns `:x` and `(apply nth [[nil] 0 :missing])` returns `nil`.
- **Fixed vector positions.** `s/tuple` checks length and element order. Vector literals supply positional types for destructuring and constant indices. `nth` also uses finite sets of indices inferred from Spec or branches. [Supported operations](../features/F331-fixed-vector-positions.md)
- **`apply` with a fixed tail.** Arguments before the final sequence and its known positions form one checked call. Local aliases and partial applications such as `(map (partial apply +) rows)` use the same spread checks on inferred argument types. Inline callback inference from the spread context requires a direct call. [Supported tails](../features/F411-apply-fixed-tail.md)
- **`apply` with a variable-length tail.** When Typespec cannot prove the minimum argument count, `TSP410-01` can show how many elements the final sequence must supply. For example, `(apply max xs)` needs at least one element. In `(apply max 0 xs)`, the fixed argument already meets that minimum.
- **Vector length after a predicate.** A normal return from `(apply distinct? xs)`, `(apply = xs)` or `(apply not= xs)` proves that the local vector `xs` has at least one element. A false result from either of the first two calls, or a true result from the last, proves it has at least two. All three calls throw on an empty vector.
- **Generics** with explicit binders and constraints:
  ```clojure
  {:t/sig '(t/all [a (r :< :fhir/resource)] [(s/coll-of r) (t/fn [r :-> a]) :-> (s/coll-of a)])}
  ```
  Immutable collections are covariant. `t/atom` and `t/volatile` are invariant in their content type.
- **Function composition.** `comp` checks each unary link from right to left and preserves the rightmost input arities. `partial` checks the captured arguments and retains the remaining positional arities. [Supported signatures and examples](../features/F233-function-composition.md)
- **Empty reductions.** With an initial value and a provably empty input, `reduce`, `reductions` and `reduce-kv` skip the inline reducer body. Without an initial value, `reduce` and `reductions` call the reducer with zero arguments on empty input and skip it on a singleton. For `reductions` the zero-argument call happens when the result is realized. Use `--code TSP2554 --reason empty-input` for inputs proved empty or `--reason possibly-empty-input` for conditional calls. Expressions that create a reducer still run. In a branch guarded by `(seq (rest xs))`, the tail is nonempty. A bare `(rest xs)` is truthy even for an empty tail.
- **Transient collections.** `(persistent! (reduce conj! (transient []) xs))` produces a vector. Typespec also tracks map and set builders from literals. It checks the receiver of two-argument `conj!` and retains the collection kind through supported updates. A local `volatile!` in the last binding of `let` can retain this kind if its only uses are direct reads and `vswap!` with stable `conj!` or `assoc!`. The proof looks at up to 256 syntax nodes. Aliasing the cell or replacing its contents leaves the type unproven. Element types, length, thread ownership and use after `persistent!` remain unchecked.
- **Element replacement.** `clojure.core/replace` preserves the input length. Vector inputs produce vectors, and other collections produce lazy sequences. A matching key replaces its element even when the new value is `nil` or `false`. For example, `(replace {:a nil :b false} [:a :b :c])` gives `[nil false :c]`. Typespec also tracks known positions through `apply`, `partial` and transducer pipelines such as `(into [] (replace {:a 1}) [:a])`.
- **Adjacent duplicates.** With known literal inputs, `(apply dedupe [[1 1 2 1]])` retains the three positions of `[1 2 1]`. A saved `distinct?` or `(partial distinct? :a)` also narrows branches for fixed literal arguments. An open-ended argument list keeps a boolean result.
- **Sequence tails.** A truthy `(next xs)` proves at least two elements and its false branch allows at most one. For `nnext` the bounds are three and two. An element can itself be `nil` or `false`.
- **Sequence slices.** `take`, `drop`, `take-last`, `drop-last`, `split-at` and `splitv-at` retain item types and length bounds through aliases, `partial` and fixed `apply` calls. After `(def first-two (partial take 2))`, `(nth (first-two [1 2 3]) 1)` is valid and index `2` is out of bounds.
- **Returning a local.** A single plain binding that returns its value directly can preserve the type of its initializer at the call site. For example, with `(defn field [row] (let [v (:v row)] v))`, `(inc (field {:v 1}))` passes and `(inc (field {:v :bad}))` fails. The rule skips tagged, destructured and multiple bindings.
- **Returning an argument.** For a stable definition such as `(defn choose [_ x] x)`, the result retains the type of the caller’s second argument. This also works through a fixed `apply`, `partial` or `comp`. The rule requires a direct reference to an unhinted, uniquely named fixed parameter. A dynamic Var or a redefined root keeps the ordinary inferred result.
- **Choosing a result.** A stable function such as `(defn choose [p x y] (if p x y))` returns the selected argument type when the caller supplies a known condition. For example, `(inc (choose 0 3 "bad"))` passes because zero is truthy. Replacing zero with `false` selects the string and reports an error. This covers a single `if`, `if-not`, `when` or `when-not` with one expression per branch. Conditions and results can read parameters or their fields via keywords, `get` and `get-in`. Branches can also return scalar literals. For `(defn pick [r] (if (:active r) (:score r) 0))`, `(inc (pick {:active true :score :bad}))` fails. With `:active false` the same call passes. A missing else returns `nil`. Both results remain possible for an unknown condition.
- **Testing an argument.** The same rule handles stable unary core tests such as `nil?`, `some?`, `string?`, `integer?` and `map?`. With `(defn fallback [x d] (if (nil? x) d x))`, `(inc (fallback nil 1))` passes. Calling `(inc (fallback false 1))` fails because the function keeps `false`. A shadowed or rebound predicate cannot establish which branch runs.
- **Conditional bindings.** When `if-let`, `if-some`, `when-let` or `when-some` binds a plain name to a parameter or field value, Typespec tracks the name in the selected branch. For `(defn pick [x d] (if-let [v x] v d))`, `(inc (pick false 1))` passes. Changing the operator to `if-some` keeps `false` and reports an error. This covers a single value per branch, without binding destructuring.
- **Defaults for fields.** In a simple `or`, `and` or conditional binding, the checked value can come from a keyword lookup, `get` or `get-in` on an argument. With `(defn amount [row] (or (:amount row) 0))`, `(inc (amount {:amount false}))` passes. With `(if-some [x (:amount row)] x 0)` instead, `false` reaches `inc` and fails. Missing keys and `nil` select the default in both functions.
- **Defaults and gates.** An inferred function like `(defn fallback [x] (or x 42))` returns the default for `nil` or `false`, and keeps an empty string or vector. Similarly, `(and enabled value)` can return the original `false` or `nil` argument. The checker tracks two to eight plain parameters, field reads or scalar literals in a single `and` or `or` expression. Arguments to the function itself are always checked.
- **Vector helpers.** For an unannotated helper returning `(mapv f xs)` or `(into [] (mapcat f) xs)`, Typespec uses a known unary return type of the caller's `f` to infer the vector element type. The second form flattens one collection layer. This also works for an outer mapper in `(comp f vec)`. A nonempty seed or an inner mapper such as `(comp vector f)` does not qualify.
- **Lists and mapped rows.** Calling `list` through a local, `partial`, `comp` or a fixed `apply` can preserve the individual slots. For `map` and `mapv` with `list` or `vector`, up to six ordered inputs and eight output rows retain their positions. For example, `(inc (ffirst (mapv list [1 "x"])))` passes while reading the string in the second row fails.
- **Reading a position.** A stable helper such as `(defn amount [xs] (:count (first xs)))` can read known positions through fields, including `second`, `last` and `peek`. With `[{:count 1} {:count :bad}]` the result is `1`. An empty vector yields `nil`. For a vector, `peek` reads the last element. For a literal list, it reads the first. A helper such as `(defn pick [xs i d] (nth xs i d))` can also use a known integer index. `(pick [nil] 0 1)` returns nil and `(pick [] 0 1)` returns 1. An out-of-range read without a default stays unresolved through a helper. These projections require known positions and a single return path. They do not assume an order for sets.
- **Field order in mapped results.** For one ordered input of up to eight maps or nil values, `map` and `mapv` can preserve the field type at each position. Given `(mapv :id [{:id 1} {:id "x"}])`, the first value is a number and the second is a string. A missing key yields nil. This also works with simple field accessors and `(into [] (map :id) rows)`.
- **Wrapping arguments in a map or vector.** For `(defn box [x] {:value x})`, `(inc (:value (box 1)))` passes and `(inc (:value (box "bad")))` reports a string where a number is required. A vector such as `(defn pair [x y] [y x])` also keeps the types in order for destructuring, indexed reads and callbacks. The rule covers up to eight fields or positions with simple literal values or direct parameter reads. Qualified keyword keys, unstable definitions and large nested types keep the ordinary inferred result.
- **Sequence arguments to map bindings.** For a stable function with an inferred map parameter such as `(defn read-id [{:keys [id]}] id)`, Typespec checks a known sequence like `(list :id 1)` using the same rules as a local map binding. Later pairs and a final map can override earlier keys. An explicit `map?` contract still requires a map. The conversion requires known positions, a single matching arity and no preconditions or postconditions.
- **Returning a destructured field.** A function like `(defn read-id [{:keys [id] :or {id 0}}] id)` returns the default for `{}` and retains `nil` for `{:id nil}`. Flat map parameters support literal selectors, simple names in `:keys`, `:strs` and `:syms`, and literal defaults. Flat positional parameters like `[[_ value]]` retain the selected vector or sequence slot. Computed defaults, rest bindings and ambiguous names keep the ordinary inferred result.
- **Field accessors.** With `(defn read-id [row] (:id row))`, `(inc (read-id {:id 1}))` passes and `(inc (read-id {:id "bad"}))` points to the incompatible string. Accessors can use keywords, `get`, `get-in` with a vector path, or `->` with keywords. Keys and defaults can be literals or fixed parameters. A present `nil` does not trigger the default. Typespec follows up to eight lookup steps with up to eight keys per path.
- **Guarded returns.** For `(defn keep-items [xs] (when (seq xs) xs))`, an empty vector gives `nil` and a known nonempty vector retains its item types. The same rule applies to `(when-not (empty? xs) xs)` with core functions. A guard on `(some? x)` preserves `false`, while `(when x x)` returns `nil` for `false`. For a collection, `when-not` can also use a checked unary predicate that proves the count is zero, such as `(defn vacant [xs] (zero? (count xs)))`. Other conditions keep the ordinary inferred result.
- **Named projections and partials.** A stable Var such as `(def source-node (comp :table :lhs))` preserves nested fields across namespaces. With `(def suffix (partial subs "abc"))`, `(suffix 1)` returns a string and `(suffix :id)` is an error. Stages must be core functions or keywords, and captured arguments must be literals. Precision depends on the callable's modeled signature.
- **Named defaults.** With `(def bump (fnil inc 0))`, callers in other namespaces can pass `nil`, use `bump` in `update`, and get a numeric result. Passing a string is an error. Typespec follows a single stable initializer with a core callback and literal defaults or integer limits such as `Long/MAX_VALUE`. Dynamic or visibly replaced Vars remain unproven. An unknown first input does not hide an incompatible later one when every matching overload rejects that input.
- **Trampolines.** `trampoline` checks the initial arguments and calls each returned function with no arguments. For example, `(trampoline (fn [x] (fn [] x)) :ok)` returns `:ok`. Keywords, maps, sets and vectors remain data. Typespec follows up to 32 calls along a path. For recursive steps it can combine literal exits from stable, single-arity definitions whose other branches return zero-argument functions that directly call another step. Unresolved chains keep an unknown result.
- **Memoized functions.** `memoize` preserves known parameter types, arities and return contracts for functions such as `(def size (memoize count))`. Calling `(size :bad)` reports an incompatible argument. The cache uses Clojure equality. For example, `(memoize identity)` can return a previously cached list for an equal vector, so Typespec leaves the collection representation unknown.
- **Text input and output.** `read-line` returns a string or `nil` at end of input. Use `(if-let [line (read-line)] (subs line 0) "")` to handle both cases. `print`, `println`, `printf`, `pr`, `prn`, `newline` and `flush` return `nil`. The corresponding string builders `print-str`, `println-str`, `pr-str` and `prn-str` return strings.
- **Keyword lookup.** `find-keyword` returns an existing keyword unchanged. A string or symbol lookup can return `nil`, even when the name is valid.
- **Integer ranges.** Typespec displays a range as `pos-int?`, `nat-int?` or `neg-int?` when its bounds match the predicate exactly. Narrower ranges keep both bounds, as in `(s/int-in 1 100)`.
- **Numeric comparisons.** `<`, `<=`, `>`, `>=` and `==` return `true` for any single argument. In longer chains, Typespec checks each reachable pair for numeric inputs. For example, `(< 2 1 :end)` returns `false` before comparing `:end`. All argument expressions still run, so `(< 2 1 (inc :end))` reports the invalid call to `inc`. Fixed integer ranges can also prove that a chain cannot succeed.
- **Absolute values.** For a fixed integer literal or a bounded `s/int-in` input, `abs` preserves the result value or range. For example, `(s/int-in -5 4)` becomes `(s/int-in 0 6)`. On the JVM the smallest long, `-9223372036854775808`, stays negative. For an untyped argument, a later check such as `(odd? (abs x))` can point back to `x`.
- **Core predicates.** Tests such as `set?`, `seqable?`, `integer?`, `ifn?` and `uuid?` return booleans through direct calls, aliases and fixed `apply` calls. `NaN?` and `infinite?` require numeric arguments. A boolean result alone does not establish a narrowing rule.
- **Predicate composition.** `some-fn` respects Clojure’s short-circuit order, including through a local alias, `partial` or `apply` with a fixed list of predicates. For example, `((apply some-fn [:name :id]) {:name "Ada" :id 1})` returns `"Ada"`.
- **Boolean predicates.** `complement` forwards the arguments to its predicate and reverses the truth test. `every-pred` checks reachable calls in Clojure evaluation order. For example, `((every-pred number? inc) :skip)` returns false without calling `inc`, while `((every-pred inc number?) :skip)` reports an argument error. In `(let [p (complement nil?)] (filter p xs))`, the result contains only non-nil elements. Stable definitions using `complement`, `every-pred` or `some-fn` with core functions or keywords retain their call behavior across namespaces.
- **Transducers in `into`.** An inline `comp` passes element types through its `map` and `filter` stages from left to right. [Supported forms](../features/F235-transducer-composition.md)
- **Literals.** `let` preserves existing literal types. `#_(t/const)` preserves the literal element types of nested map, vector and set literals. `#_(t/satisfies T)` checks the inferred type against `T` and keeps the inferred type. [Supported contracts and examples](../features/F280-literal-preservation.md)
- **Narrowing** after `if`/`when`/`cond`/`case`/`when-let`, `some?`/`nil?`/type predicates/`instance?`/`=` with a literal/`contains?` on a map. For a function with one positional parameter, the checker can infer independent truthy and falsy facts from its body. An explicit `{:t/guard '{:type ::patient :mode :checked}}` requires a truthy proof. Add `:two-sided true` to require a falsy proof. The trusted form `{:t/guard '::patient}` supplies a truthy fact and is counted once per declaration in the trust budget. `filter`, `filterv` and `take-while` narrow elements using the truthy fact. `remove` uses the falsy fact.
- **Validation evidence.** Enable a scalar Spec in `:validated-specs` to require `(t/validated :ns/key)` in a type-only signature. A successful `s/valid?` on a local value establishes that evidence for the branch. The project opts into a stable runtime Spec registry. [F260](../features/F260-opaque-refinements.md)
- **Tagged conformation.** `s/conform` of a known `s/or` yields tagged entries or `:clojure.spec.alpha/invalid`. After checking `s/invalid?`, destructure the entry and use `case` on its tag to narrow the payload. The `contracts` command adds a `conform` field to referenced tagged specs. [Supported specs and example](../features/F261-spec-conform.md)
- **Exhaustiveness**: `case` over literal unions, `cond` using `=` on a single variable, `condp` using `=` over a finite result, and `defmulti` with closed dispatch (`{:t/closed true}`). A `cond` without `:else` yields `T | nil`; this is not an error.
- **nil-punning**: `(first nil)` → `nil`, `(seq x)` narrows to a non-empty collection, lookup on an unknown receiver may yield an unknown result. Passing an unknown value to a concrete contract gives `TSP210-01`.
- **Literal dispatch.** If a stable function's body is a `case` on a
  parameter, an argument with up to 32 known literal alternatives can select
  the return types of the reachable branches. For example, `(defn bound [v op] (case op :>= {:start v} :<= {:end v}))`
  makes `(bound x :>=)` a map with a required `:start`. This works with
  up to 32 distinct keyword, string, boolean or nil labels, including
  grouped labels, and fixed arities with inferred returns. An unmatched
  literal uses the explicit default when available. Unknown arguments,
  opaque branches and bodies with `recur` keep the ordinary inferred return type.
- **Collection length.** Literal `:min-count` and `:max-count` bounds participate in assignability. `:count` is exact for Spec vector and set kinds. A successful `seq` or a false `empty?` guarantees a first position. Its element type can still include `nil`. Direct `partition-all` calls preserve nested group types. Direct `interpose` calls propagate length bounds and include the separator type when there can be at least two input elements. Direct `concat` calls combine element types and sum known length bounds. Comparing `count` with an integer literal using `=`, `not=`, `<`, `<=`, `>` or `>=` narrows length in both branches. [Length and positions](../features/F330-tuples-and-nonempty.md)
- **Unknown, any, and never.** An explicit unknown callee needs a callable guard such as `ifn?`. Coverage reports origins of unknown values and compatibility steps that rely on `any?`. A cast cannot prove that an expression never returns. [F210](../features/F210-unknown-any-never.md)
- **Exceptions and assertions.** `throw` checks a `Throwable | nil` operand and yields `t/never`. A `finally` without a normal exit makes the whole `try` yield `t/never`. `assert` checks its condition and reachable failure message. Subsequent types account for compilation with assertions disabled. [F420](../features/F420-control-flow.md)
- **String keys** and **map tails**: `t/keys-str` and `t/keys ... :rest` from section 1.

### Clojure specifics

| Construct | Rule |
|---|---|
| `as->` | bind the input and each intermediate result using the same `let` pattern, including vector and map destructuring. A step that always throws ends the thread. |
| `some->`, `some->>` | check steps reached by non-nil values, including `false`. When a step can only return `nil`, skip the remaining steps. When a step throws on every path that reaches it, preserve any earlier `nil` result or infer `t/never`. |
| `format`, `apply format` | For a known template and exact argument list, report missing values with `TSP2554`. For example, `(format "%2$s" "x")` needs a second value. Explicit indices and reuse via `%<s` leave ordinary numbering unchanged. Extra values are legal. `TSP2345` points to an incompatible numeric argument, for example the string in `(format "%d" "42")`. Character and date conversions check JVM types too. For example, `%c` accepts `(int 65)` but rejects the Long literal `65`, while `%tY` accepts epoch milliseconds as a Long. These conversions accept `nil`. Reused arguments get one error at the first incompatible conversion. In tests, a direct call inside `thrown?` or `thrown-with-msg?` expecting the corresponding format exception is allowed. A specific catch also works unless the handler throws again. Fixed text contributes to minimum string length. Dynamic templates and unsupported syntax such as locale grouping flags retain ordinary function checking. |
| `slurp`, `spit` | check the minimum arity and infer `string?` and `nil?` respectively. Sources, targets, and options remain open to `IOFactory` extensions. |
| `booleans`, `bytes`, `chars`, `shorts`, `ints`, `longs`, `floats`, `doubles` | Cast to the corresponding primitive JVM array. Preserve `nil` and known lengths. A vector or an incompatible array class causes `TSP2345`. |
| `bytes?`, `char?` | Narrow values to `byte[]` and `java.lang.Character` in branches and filters. |
| `alength` | checks JVM array arguments and returns the known literal length or `int?`. Array hints such as `^bytes` and `^objects` carry their JVM types. |
| `byte-array`, `object-array`, other primitive array constructors | infer the concrete JVM array class and check arity and known invalid size arguments. Primitive constructors check the scalar fill or the consumed elements of a sequence. For example, `(int-array 1 [1 :bad])` uses only the first element. |
| `make-array` | infers the array class and rank from a class literal, a primitive wrapper's `TYPE` field or literal `Class/forName`. Checks size types, known negative or overflowing dimensions and the JVM rank limit. |
| `(into-array Class values)` | expects a JVM `Class` as the component and infers the array class when the component is known. Reference arrays accept `nil` and values assignable to the component, including the actual boxed class of numeric elements. Checks known primitive values using Clojure's checked casts for `byte`, `short`, `int`, `char`, and `float`, and JVM unboxing and widening for `long`, `double`, and `boolean`. |
| `(into-array values)` | uses the known runtime class of the first value and checks later values against it. An empty input or a first value of `nil` produces `Object[]`. An unknown component keeps the covariant `Object[]` type, with the length when known. Both arities accept `nil`, JVM arrays, `Seqable`, `Iterable`, `CharSequence`, and `Map` as sources. |
| `to-array` | preserves the component class and length of an existing reference array. Converts primitive arrays, strings, maps, and iterables to `Object[]`, and converts `nil` to an empty `Object[]`. |
| `to-array-2d` | checks an outer Java `Collection` and converts its rows using the `to-array` rules. Returns `Object[][]` with the known outer length when available. |
| `aget` | uses the JVM component type at each index and checks known index bounds. Reference elements may be `nil`. JVM descriptor hints such as `^"[[I"` preserve the array type. |
| `aset` | checks known index bounds and reference or primitive components. A widened local hint preserves the component inferred from the initializer. The direct three-argument primitive form returns the component type. Multi-index calls and calls through function values use reflective stores and return the input value's type. Uncertain JVM overloads receive a diagnostic. |
| `aclone` | checks the input and preserves the JVM class of the shallow copy, including a more precise component inferred through a widened hint. |
| `amap` | checks the body as a write into a clone with the input array's JVM class. The body sees a JVM `long` index and the clone binding. |
| `areduce` | uses the initial value on a known empty array and checks a known one-element array at index `0`. For longer or unknown lengths it joins the initial accumulator with values reached on later iterations. |
| `aset-boolean`, `aset-byte`, `aset-char`, `aset-short`, `aset-int`, `aset-long`, `aset-float`, `aset-double` | check the primitive component using JVM widening rules, validate index types, known bounds and value coercion, and return the type of the original value. |
| `defrecord R [a b]` | nominal class + fields + open extra keys; `assoc` preserves `R`, `dissoc` of a field yields a map |
| `defprotocol` | method `s/fdef` contracts check `reify`, `extend-type`, `extend-protocol`, and literal `extend` method maps across namespaces. `extend-protocol` and `extend` allow partial implementations. [F430](../features/F430-protocols.md) |
| `defmulti` / `defmethod` | the shared `s/fdef` checks calls and method bodies across namespaces. String dispatch narrows by a required tag. `class` and `(comp class :key)` refine an argument or a field using JVM inheritance. [F440](../features/F440-multimethods.md) |
| `reduce` with a tuple accumulator | tracks slots separately for small sets of fixed vector shapes. When a branch returns `[items]` instead of `[items size]`, destructuring can bind `size` to `nil`. Growing vectors fall back to a shared element type. |
| `reduce-kv` | checks the accumulator, key and value against the reducer's signature. Key and value types come from `s/map-of`, known map entries or a vector's index and element types. An empty input or `nil` returns the initial accumulator. [F230](../features/F230-generics-and-hof.md) |
| `iteration` | with literal options, checks the step against the initial token and tokens returned by `:kf`. It uses `:somef` to filter pages and `:vf` to determine the element type. The result implements `Seqable` and `IReduceInit`. |
| `group-by` | checks the key function and infers non-empty vector values. A lookup can return `nil` when the key is absent. [F330](../features/F330-tuples-and-nonempty.md) |
| `keys`, `vals` | preserve key and value types from `s/map-of` and maps whose entries are known. An empty input returns `nil`. [F310](../features/F310-maps-and-destructuring.md) |
| `get` with a computed key | uses the `s/map-of` value type when the key type can match. A missing key returns the supplied default or `nil`. [F310](../features/F310-maps-and-destructuring.md) |
| `get` with a known string key | reads the field type and uses the default for absence. A present `nil` remains `nil`. [F310](../features/F310-maps-and-destructuring.md) |
| `assoc`, `assoc-in`, `hash-map`, `array-map` as function values | Local aliases and `partial` preserve known keys, nested paths and vector positions. Complete argument lists are checked for missing values. Open `apply` tails may leave the result unknown. |
| `assoc`, `dissoc` with literal string keys | preserve the types of sibling fields and track which fields were added or removed. [F310](../features/F310-maps-and-destructuring.md) |
| `get` on a vector | uses fixed positions and bounds for known integer indices. A computed index uses the element type and includes the default or `nil` if the position may be absent. [F331](../features/F331-fixed-vector-positions.md) |
| `reverse` | preserves the element type and known length bounds. Fixed positions retain their types in reverse order. [F330](../features/F330-tuples-and-nonempty.md) |
| `(into vector source)` | adds the length bounds of the target vector and the source. [F330](../features/F330-tuples-and-nonempty.md) |
| `vec` | converts the source to a vector while preserving length bounds and the types of known positions. [F330](../features/F330-tuples-and-nonempty.md) |
| `ffirst`, `fnext`, `nfirst`, `nnext` | Track nested positions and empty tails through direct calls and callbacks. For example, `(first (nfirst [[:key 1]]))` returns `1` and `(nnext [1 2])` returns `nil`. |
| `with-meta`, `vary-meta` | Preserve known Clojure collection shapes, symbols and function signatures, including via `partial` and `apply`. Metadata must be a map or nil. The updater receives possibly nil metadata and any extra arguments. Replacing metadata drops earlier proofs of protocol implementations supplied by metadata. |
| `partition-by` as a function value | Check the key function on nonempty inputs. Small literal sequences can preserve exact runs through aliases and `partial` with `identity` or a keyword. For example, `((partial partition-by identity) [1 1 2])` has two groups of lengths two and one. |
| `shuffle`, `flatten` as function values | Aliases, `apply` and `comp` preserve element types and known length bounds. `shuffle` requires a Java collection and forgets the order. `flatten` descends through sequential values. |
| `doall`, `dorun` | Check the sequence and the optional numeric limit, including through `partial` and `comp`. A known empty sequence leaves the limit unused. `doall` returns the original collection even when a limit is given. `dorun` returns `nil`. |
| `some`, `every?`, `not-any?`, `not-every?`, `run!`, `group-by` | Check callback inputs through local aliases and `partial`. A known empty input skips the callback. On fixed vectors, `(some identity [false 2 "x"])` returns `2` and `(some identity [false nil])` returns `nil`. |
| `mapcat` | Checks each callback input and the sequence it returns, including through `partial` and `apply`. The output length combines the shortest input with the bounds of each returned sequence. For example, `(mapcat vector [1 2] [3])` has two elements. |
| `sort`, `sort-by` | Retain element types and length bounds through `partial`, `apply` and `comp`, including calls with an explicit comparator. The checker validates key functions only when the input can contain at least two elements. It preserves a known singleton without assuming the original order of longer inputs. [F330](../features/F330-tuples-and-nonempty.md) |
| `distinct` | Keeps the first occurrence of each known literal and the resulting sequence length, including through `comp` and `partial`. For example, `(second ((comp distinct conj) [:a :a] :b))` has type `:b`. Calling `distinct` on a map or set fails when the sequence is realized. |
| `conj` | preserves vector positions and grows both length bounds, including through `partial`, `update`, and `swap!`. With an open tail, `(apply conj [1] xs)` adds the length bounds of `xs` to the initial length and keeps up to 16 known leading positions. A single argument passes through unchanged. With items, the target must be a persistent collection or `nil`. [F330](../features/F330-tuples-and-nonempty.md) |
| `pop` on a vector | removes the last element, preserving the types of positions in the remaining prefix. A known empty alternative triggers `TSP330-02`. [F330](../features/F330-tuples-and-nonempty.md) |
| `peek` on a vector | reads the final position when known. An empty vector returns `nil`. [F330](../features/F330-tuples-and-nonempty.md) |
| `last` | uses the final position's type when known. A positive lower length bound guarantees that the last element exists. [F330](../features/F330-tuples-and-nonempty.md) |
| `drop-last` | subtracts a known non-negative integral drop count from the length bounds, with a floor of zero. The one-argument form drops one element. Fixed positions in the remaining prefix retain their types. [F330](../features/F330-tuples-and-nonempty.md) |
| `butlast` | removes the final position and preserves the remaining length bounds and fixed positions. Inputs shorter than two elements return `nil`. [F330](../features/F330-tuples-and-nonempty.md) |
| `clojure.string/split`, `split-lines` | A known string, including a local with one literal value, can give an exact length and up to 64 known positions. For `split` the checker recognizes literal alternatives and the whitespace patterns `#"\s"`, `#"\s+"`, `#" +"` and `#"\t+"`. Destructuring can yield nil for missing fields, including the first field when the delimiter consumes the entire input. For example, `(str/split "a," #",")` drops the trailing empty field and `(str/split "a," #"," -1)` keeps it. The checker limits this analysis to 4096 input characters and 256 pattern characters. |
| `map`, `mapv`, `pmap` | check the callback against input element types and use the shortest input's length for the result. `map` and `pmap` return a sequence. `mapv` returns a vector. [F330](../features/F330-tuples-and-nonempty.md) |
| `pcalls`, `pvalues` | Check each zero-argument callback or delayed expression. The result sequence preserves order and length. For example, `(second (pvalues 1 "ok"))` returns a string. |
| `doall` | returns the input collection with its original type, including its bounds and known positions. [F330](../features/F330-tuples-and-nonempty.md) |
| `filter`, `filterv`, `remove` | narrow the output element type using a checked predicate and preserve the input's upper length bound. The result can be empty. [F330](../features/F330-tuples-and-nonempty.md) |
| `take-while`, `drop-while`, `split-with` | Direct calls, aliases, `partial` and `apply` check the predicate on reachable elements. When the cutoff is known, the first failing item belongs to the tail. For example, `((partial drop-while identity) [1 false 2])` starts with `false`. |
| `keep`, `keep-indexed`, `map-indexed` as values | The two-argument forms check callback inputs through aliases, `apply` and `partial`. Indexed callbacks receive a zero-based index. Empty inputs skip invocation. `(partial keep identity)` retains known positions after dropping nil, including false values. |
| `(map-indexed f coll)` | checks `f` with an `int?` index and the input element type. The inferred sequence carries the callback's result type and the input's length bounds. [F330](../features/F330-tuples-and-nonempty.md) |
| `atom` | `(t/atom T)` is invariant in `T`. Both `@` and `deref` read `T`. `deref` also reads typed contents through a local alias or a callback such as `(map deref cells)`. `reset!`, `reset-vals!`, and `compare-and-set!` check the new value. `swap!` and `swap-vals!` check the callback. The `*-vals!` forms return a typed `[old new]` pair. Bind a local snapshot to narrow one read. [F340](../features/F340-mutation-and-variance.md) |
| `binding`, `eval`, `resolve` | `t/unknown` |

### Macros

Typespec checks macros through these sources of information:

| Way | When |
|---|---|
| built-in rule | Core forms such as `let`, `fn`, `for`, `doseq`, `->`, `cond->`, and `with-open`. Diagnostics refer to the original form. |
| source function wrapper | a single syntax-quoted call passes the original expressions to a public source function in order. The checker uses the function’s argument and return types at the macro call. [F610](../features/F610-macro-contracts.md) |
| source Spec check | a fixed syntax-quoted `s/conform` guard rejects invalid input and forwards the original arguments to a known function. The original Spec checks the argument at macro call sites. [F610](../features/F610-macro-contracts.md) |
| `:lint-as` | use the rules of a supported built-in form, for example `{my.app/with-item clojure.core/let}` |
| `:macro-contracts` | describe a binding body or a function-like macro with `{:shape :expression-args :sig [...]}` |

`with-open` checks that each known resource exposes a public instance
`close()` and reports problems at the initializer. Explicitly nilable
resources report `TSP2531`. A definitely nil resource still allows the
body to run, but closing it prevents the result from reaching the caller.
For example, `(inc (with-open [r nil] "x"))` reports the invalid resource
without an additional error on `inc`. A definitely nil input to
`with-in-str` fails before its body starts.
With `--strict`, opaque resource types report
`TSP210-01`. [F420](../features/F420-control-flow.md)

Set `:clj-kondo-lint-as true` to import `:lint-as` from `.clj-kondo/config.edn`. Typespec resolves alias chains, validates call shape, and reports errors on the original source. A source macro without a known rule gives `TSP7031` and returns `t/unknown`. [F610](../features/F610-macro-contracts.md)

`cond->` and `cond->>` check each reachable step and combine the accumulator types from executed and skipped steps. [Examples](../features/F611-conditional-threading.md)

For a helper such as `(defn amount [x] (cond-> x (map? x) :amount))`, Typespec uses the caller’s arguments to choose between the field and the original value. This refinement requires a single recognized read and a test Typespec can track.

In `(cond->> k flag (get m))`, the threaded argument is the key. A plain map used as a key misses a closed plain map with only keyword fields, so `get` returns its default or `nil`. Conversely, `(get {{} 1} {})` returns `1` because the only possible key is an empty map.

`time`, `lazy-seq`, `lazy-cat` and `future` check their bodies and report diagnostics at the original expressions. Each argument of `lazy-cat` is a separate deferred body. Known positions survive concatenation, so `(apply subs (lazy-cat ["text"] [1]))` returns a string. For up to 16 parts, effect analysis can use known positions to exclude later parts from a `first`, `second`, `nth` or `empty?` read. [Wrapper types](../features/F612-core-wrapper-bodies.md)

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

- Hints on parameters and the result form a signature. The checker reads symbolic and string class names, `^{:tag ...}` metadata, and `:tag` in a `defn` attribute map. A return tag on the parameter vector applies to that arity, including on `fn`.
- Class names are part of the type language: `{:t/sig '[String long :-> (s/nilable java.time.Instant)]}`, `(s/coll-of java.util.UUID)`, `(t/class java.util.List String)` for Java generics.
- `t/class` accepts concrete reference class names and nested `t/class` forms as type arguments for Java generic classes and interfaces. The checker checks arity and erased upper bounds. Known arguments are invariant at contract boundaries. A raw or wildcard source yields an incomplete compatibility check.
- A `^String` hint produces a platform type, as in Kotlin's `String!`. Coverage tracks its nil flow. With `:strict-nil`, the checker treats it as `String | nil` and requires narrowing before `(.length s)`. Primitive hints such as `^long` and `^double` exclude nil.
- A permissive element read does not make the fallback branch unreachable. For example, `(if (first xs) :ok (inc :invalid))` still checks the last expression for a vector of integers that may be empty, even with `:strict-nil false`.
- Strict nil checks also apply to platform values stored in maps, tuples and collections. The same value can satisfy a non-nil contract after a local guard such as `when-let` or `some?`. [Nil and platform types](../features/F320-nil-and-platform.md)
- `t/sig` and hints must agree: `^long` in the code and `string?` in the signature give `TSP2322`.

### 4.2 The type checker checks hints

| Check | Example | Code |
|---|---|---|
| hint contradicts the inferred type — a `ClassCastException` caught before running | `(let [^String s (count xs)] ...)` | `TSP2322` |
| return hint on the name instead of the arg vector (breaks callers) | `(defn ^long f [x] ...)` | `TSP7021` |
| reflection: the class is unknown | `(.getName x)` with `x : t/unknown` | `TSP7020` |
| reflection: the class is known, but the compiler does not see it | `x` is proven `File`, no hint | `TSP7023` + fix |
| ambiguous direct JVM overload | `(java.io.File. nil)` matches both `String` and `URI` | `TSP7022` |
| boxed math on a hot path | `(+ a b)` with `a : Long` boxed | `TSP7024` (opt-in) |
| primitive input or result with more than four arguments | `(fn ^long [a b c d e] 1)` | `TSP7025` |
| unsupported primitive or variadic primitive arity | `(fn [^int x] x)`, `(fn ^long [x & more] x)` | `TSP111-03` |
| unresolved hint or an unproved downcast | `^MissingClass`, `^String` on an unknown binding | `TSP111-01`, `TSP111-02` (opt-in) |
| useless hint: the type is already known to the compiler | `^String (str x)` | `TSP7026` (hint) |

**Hint fixes.** `TSP7023` can suggest a receiver hint. The edit is marked `safe` for a proven non-nil receiver and a single accessible zero-argument method. Other hint edits are marked `review`. After a conditional step in `cond->` or `cond->>`, the compiler needs the receiver class on both branches. Typespec omits the edit there because tagging the previous step alone may leave the call reflective.

### 4.3 Java types from bytecode

Names imported with `ns :import` or a literal top-level `clojure.core/import`
are available to the checker. Top-level imports can use a core alias or
rename and a package list, including from the selected Clojure reader branch.
Quote a package list when its package name has no dot.

- **Classes, interfaces, inheritance**: subtyping follows Java (`ArrayList <: List <: Collection`), and Clojure collections are Java collections too (`IPersistentVector <: java.util.List`).
- **Methods, constructors, static fields, varargs**: Typespec checks arity and arguments. Direct calls use exact JVM parameter matches and proven reference specificity where the compiler types are known.
- **Date and time factories.** Typespec tracks non-null arguments and successful results for known overloads such as `LocalDate/of`, `LocalDate/parse` and `LocalDateTime/of`. For example, `(.getYear (LocalDate/of 2025 1 1))` passes with strict nil checking, while `(LocalDate/of 2025 nil 1)` reports `TSP2531`. Calendar validity is checked by the JVM at runtime.
- **Method functions.** `(memfn ^String substring start)` takes a string receiver and a start index. Typespec checks the Java overload when the function is called, including through `apply`, `partial`, `map` and stable Vars. Without a hint, the receiver type can come from the call. Review suggested hints before applying them because one function may serve several receiver classes.
- **Java constructors.** `(Class. ...)` and `(new Class ...)` check arity and arguments against public signatures and preserve the constructed type. [F520](../features/F520-java-overloads.md)
- **Public static fields.** `Class/FIELD` uses the declared JVM type. Reference fields have platform types unless a contract establishes nullability. Known non-null constants include `BigInteger/ONE`, `BigDecimal/ZERO` and `Instant/EPOCH`. Primitive fields retain their JVM class for array checks. [F510](../features/F510-jvm-contracts.md)
- **Public instance fields.** `(.-field receiver)` checks the receiver and uses the field's declared JVM type. `(.field receiver)` prefers a zero-argument method and reads the field if there is none. [F520](../features/F520-java-overloads.md)
- **Full dot forms.** `(. receiver member args...)` and `(. receiver (member args...))` use the same JVM overload checks. A bare name with zero arguments can resolve to a field, and a parenthesized member always calls a method. [F520](../features/F520-java-overloads.md)
- **Java field assignment.** `set!` checks field writability and value compatibility and returns the original value type. [F340](../features/F340-mutation-and-variance.md)
- **Clojure assignment.** `set!` rejects immutable locals and final fields. A `deftype` field marked `^:volatile-mutable` or `^:unsynchronized-mutable` can be assigned directly. A local shadowing that field remains immutable. Writing a Var with `set!` or `var-set` requires a thread binding. Typespec flags known non-dynamic Vars and leaves the presence of a binding for dynamic Vars unchecked.
- **Java varargs in Clojure 1.12.4.** The trailing JVM array is one argument. For example, `(String/format "%s" (into-array String ["text"]))` type-checks, and a vector in that position gives `TSP2345`. Both overloads of `String/format` check known array lengths against the literal template. An empty array can produce `TSP2554`, while a null array supplies null for every argument. [F520](../features/F520-java-overloads.md)
- **Java overload applicability.** When every overload of the given arity rejects an argument, Typespec reports `TSP2345`. If the rejected positions differ, the diagnostic points to the call and lists the closest signatures. [F520](../features/F520-java-overloads.md)
- **Inherited generic returns.** When a concrete receiver binds a superclass or interface type variable, Typespec preserves its known JVM class and concrete nested arguments for supported collection types. Raw receivers and unresolved variables retain the erased return. [F530 scope](../features/F530-java-generics-nullability.md)
- **Nullability**: Runtime-visible JSpecify `@Nullable`/`@NonNull` and `@NullMarked` scopes. Typespec retains separate nullability for supported concrete nested arguments on the method declaration. Unannotated reference results follow platform rules (section 4.1).
- **`instance?`, `cond->` and `case` on classes** narrow types; `(instance? Long x)` narrows to `Long`.
- **`reify`, `proxy`, `deftype`, `defrecord` implementing interfaces**: method signatures are checked against the interface.
- **Functional interfaces** (Clojure 1.12): a Clojure fn passed where `java.util.function.Function` is expected is checked as `(t/fn [A :-> B])`.
- **Arrays** — use hints such as `^bytes` and `^"[Ljava.lang.String;"` with `aget` and `aset`.
- **Checked exceptions** are not tracked: Clojure does not have them.

Java declarations need no externs: the bytecode on the classpath is the `.d.ts`. Externs are only for nullability overrides, e.g. `{java.util.Map/get [K :-> (s/nilable V)]}`.

---

## 5. Third-party libraries — externs

`typespec check --incremental` stores checked body results in `.typespec/check-cache.edn` and rechecks dependent groups after source or declaration changes. Loaded sidecars and extern contracts can link namespaces outside the source graph, so a source edit in these projects rechecks all bodies. When source contents and checking inputs match, the CLI can return the saved report without parsing the sources again. Use `typespec check --no-incremental` for a full check when the project enables incremental checking in `typespec.edn`. [F720](../features/F720-module-interfaces.md)

`typespec check --sarif > typespec.sarif` writes diagnostics in SARIF 2.1.0
for code scanning. The report includes rules, repository-relative source
locations, and related locations. The command uses the usual check exit codes.

`typespec emit <ns>` checks the project and writes a versioned EDN bundle with public signatures and their transitive named types. Files and JAR resources can load the bundle through the usual extern configuration. [F710](../features/F710-externs-and-exports.md)

Use `:extern-pins` to require an expected SHA-256 and optionally a target Clojure version for a bundle. Argument diagnostics can link to the extern declaration, and the contract index identifies trusted externs. Enable `TSP711-02` to report missing third-party declarations. [F711](../features/F711-external-declarations.md)

```clojure
;; typespec/externs/db.edn
{vendor.db/open [string? :-> :vendor.db/datasource]
 vendor.db/query-one [:vendor.db/datasource string? :-> (s/nilable :vendor.db/row)]
 :vendor.db/datasource javax.sql.DataSource
 :vendor.db/row (s/map-of keyword? any?)}
```

Set `:externs ["typespec/externs/db.edn"]` in `typespec.edn` to load this file as EDN. `:extern-resources` loads a named classpath resource. [Externs and exports](../features/F710-externs-and-exports.md)

When a dependency ships Clojure source, `:dependency-sources` makes its declarations available to project callers.

```edn
{:dependency-sources ["next/jdbc.clj" "next/jdbc/specs.clj"]}
```

Each name selects one local `.clj` or `.cljc` resource on the checker's JVM classpath. Typespec reads its namespace, Vars, types, and macro declarations without loading the namespace. A local project namespace takes precedence. The check reports diagnostics for project code and errors reading the selected resources. Dependency function bodies are outside the project check. Incremental reports are invalidated when the selected resource bytes change.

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

Set `:forbid-ignore #{TSP2345}` in `typespec.edn` to keep that code visible
through local `t/ignore` directives. A directive targeting a protected code
produces `TSP830-02`. With `:audit-ignores true`, the check summary counts
local suppressions and the JSON output includes the original diagnostics,
their directive ranges, and reasons in `ignore-audit`.

For a one-off review, run `typespec check src --summary --audit-ignores`.
The text report shows up to five suppressed diagnostics, errors first.
Text filters such as `--focus` also select these examples. The suppression
count covers the full check. With this flag, JSON includes the complete
`ignore-audit` and SARIF stores it under `runs[0].properties.ignore-audit`.
Suppressed findings stay outside the visible diagnostics, SARIF results
and error totals. The flag leaves the baseline policy and exit status
unchanged. It applies only to `check`.

`#_(t/const) [:active :pending]` preserves literal element types.
`#_(t/satisfies ::patient) patient` checks compatibility and preserves the
type of `patient`. These directives add no trust entries.

**Trust budget.** Generate an EDN snapshot from the accepted revision with
`typespec baseline`. Set `:baseline "baseline.edn"` in `typespec.edn` and
run `typespec check` in CI. The check keeps known errors visible and fails
on new errors, new `t/any`, `t/cast`, `t/ignore` or trusted guard sites,
growth in any tracked category, or a public contract change requiring review.

---

## 7. Configuration

Choose an alternate checker configuration with `typespec check --root PROJECT --config FILE`.
Relative configuration paths, source paths, externs, and baseline files resolve from the project root.
The selected file replaces the root `typespec.edn` and explicit CLI flags take precedence.
The same option is available for `baseline`, `coverage`, `fix`, `type-at`, `contracts`, `sig`, and `emit`.

```clojure
;; typespec.edn
{:paths ["src"]
 :clojure "1.13.0-alpha11"
 :externs ["typespec/externs/vendor.edn"]
 :extern-resources ["vendor/types.edn"]
 :incremental true
 :strict false
 :strict-nil false
 :lint-as {my.app/with-item clojure.core/let}
 :macro-contracts {my.app/format-id {:shape :expression-args
                                     :sig [int? :-> string?]}}
 :levels {TSP7020 :off TSP7031 :warning}
 :suppress-warnings {TSP210-01 #{:unknown}}
 :baseline ".typespec/baseline.edn"}
```

Use `:suppress-warnings` to hide warnings by diagnostic code and reason.
Every reason on a warning must appear in the rule's set. Use `:all` to
hide every warning for a code, including warnings without a reason.
The filter uses the severity after `:levels`, so `--strict` errors stay
visible. The text summary and JSON field `suppressed-warnings` report how
many warnings the filter hid. Run `typespec check --show-suppressed-warnings`
to bypass this filter for one check.

Declare `{:typespec/strict :local}` in an `ns` form to enable strict checks
within that namespace. Use `:transitive` to include statically visible
source dependencies. Alias-only `:as-alias` entries are outside the
dependency closure. The JSON field `strict-namespaces` reports each
declared scope and any dependency paths. `:strict-nil` is independent.

Set `:levels {TSP820-01 :warning}` to flag direct, single-argument calls to
`clojure.core/str` when the argument type explicitly admits `nil`.

`TSP8002` flags a bare core predicate used as an assertion in `assert`,
`clojure.test/is`, `:pre` or `:post`. For example, `(assert boolean? active?)`
always passes because the predicate function is truthy. The second argument
is the failure message. Write `(assert (boolean? active?))` to check the value.
When the message is a local variable, the suggested edit wraps both symbols
in parentheses. It requires review because the change activates the check.
With assertions disabled, the check still applies to `clojure.test/is`.

For a single direct parser call in `thrown?` or `thrown-with-msg?`, Typespec
checks the exception class for invalid scalar literals. For example,
`(parse-long 42)` throws `IllegalArgumentException`, while `(parse-uuid 42)`
throws `ClassCastException` and `(parse-uuid nil)` throws `NullPointerException`.
In test code a matching, specific `catch` also handles the diagnostic,
provided its handler does not rethrow. Production calls keep the diagnostic.

The same diagnostic checks single-argument comparisons. In
`(is (= expected) actual)`, the comparison always returns true and
`actual` supplies the failure message. Write `(is (= expected actual))`.
With one argument, `not=` returns false and `==`, `<`, `<=`, `>` and `>=` return true.

Set `:assert-mode :enabled` when the application compiles standard `assert` calls with `*assert* true`. Their successful paths then refine subsequent expressions. Set `:assert-mode :disabled` when the compiler elides assertions. The default checks the expressions inside `assert` and makes no assumption about whether assertion failure can terminate control flow. [Control flow](../features/F420-control-flow.md)

With `:baseline` configured, `check --json` reports the CI result in
`baseline`. Exit status 1 means the comparison found a regression.
Exit status 2 means the snapshot could not be used. For example, if
a source file recorded in the snapshot disappears from the scan,
`TSP840-04` lists the missing paths. This also applies when an empty
directory would otherwise pass without `--require-sources`.
The snapshot path is relative to the project root. The `baseline` command writes
its EDN to stdout for explicit review and capture. The snapshot records
the checker and runtime versions and the check policy. Pin the checker
build in CI. When upgrading, generate a new snapshot from the accepted
revision and review the changes before using it.

---

## 8. CLI and JSON for agents

The optional [POSIX launcher](../bin/typespec) uses HotSpot Java 25 or
newer from `JAVA_HOME/bin` or the current `PATH`. Keep it alongside
`typespec.jar` or set `TYPESPEC_JAR` to the JAR path. For a local build,
run `TYPESPEC_JAR=target/typespec.jar bin/typespec check src`. To include
dependency classes, set `TYPESPEC_CLASSPATH` to a colon-separated classpath.

The launcher uses Parallel GC and leaves the available processor count to
the JVM. With `check` first, it sets a 256 MiB heap, `-XX:NewRatio=6`,
`-XX:TieredStopAtLevel=1` and `-XX:CICompilerCount=1`. The last setting
limits the JVM to one compiler thread to reduce native memory use. Typespec
can still check files in parallel. The smaller young generation reduces
peak memory and can increase collection frequency.

Other invocations use a 384 MiB heap and keep tiered compilation.
With `lsp` first, the launcher sets `-XX:CICompilerCount=2` to limit
compiler memory during editor sessions. Putting options before the
command leaves the compiler settings at JVM defaults.
Set `TYPESPEC_HEAP` to a Java heap size such as `512m` to change the limit.
The process needs memory beyond the heap. For custom JVM flags or a
different JVM implementation, use `java -jar typespec.jar` directly.

```bash
typespec check src --summary         # counts and first examples by code
typespec check src --errors-only     # error locations and notes
typespec check src --code TSP2345 --code TSP2554 # two groups of diagnostics
typespec check src --json            # diagnostics and source coverage
typespec check src --require-sources # fail CI if no sources are found
typespec check src --require-complete-sources # fail CI if any source input could not be read
typespec check src --effects --json  # immediate and latent effects
typespec watch src --incremental --json # one check report per batch of saved changes
typespec contracts src --json        # public signatures, specs, and source uses
typespec contracts-diff ../base src --json # check public contracts against a baseline checkout
typespec sig app.patients            # inferred and declared ns signatures
typespec type-at src/app/p.clj:14:9 --json # expression type, range, and source hash
typespec type-at src/app/p.clj:14:9 --stdin --json < editor-buffer.clj
typespec fix DIAGNOSTIC_ID --json    # preview a safe fix
typespec fix DIAGNOSTIC_ID --apply --sha256 SOURCE_SHA --json
typespec coverage --trust            # proven types, gaps, budget
typespec coverage src --json         # per-expression observations and type paths
```

Use `typespec --help` to list commands. Unknown commands, unknown flags,
and flags with missing values exit with status 2. With `--json`, the error
message is in `error`. Put `--` before paths that start with `-`.
Source paths can be absolute or relative to `--root`. `check` exits with
status 2 if the project root or an explicitly supplied source path is missing.

`check` reports source coverage from discovery and the Clojure reader. The
text report lists up to five files read and shows source input gaps. In
JSON, `source-coverage` contains the number of `.clj` and `.cljc` files
`found`, the number successfully `read`, and their paths in `files`.
Overlapping inputs such as `src`, `./src`, and `src/app.clj` count each
source once. `gaps`
identifies missed or unreadable paths, syntax errors, and errors in configured
dependency sources. A symbolic link that cannot be followed is reported as
`unresolved-link`. A gap includes a source `range` when available. `status`
is `partial` when there are input gaps, `empty` when the scan found no sources,
and `complete` otherwise. SARIF carries the same summary in the run's
`properties`. Per-expression proof coverage is available via `coverage`.
Its report also marks skipped source paths, unreadable files, invalid UTF-8,
and parse failures as gaps. `source-hashes` contains files decoded as valid UTF-8.

`check --summary` begins with totals, trust counters and source coverage.
When errors span several files, it lists up to five files by descending
count of visible errors, breaking ties by path. It groups visible errors
and warnings separately by code. Groups with more
diagnostics come first, with ties sorted by code. Each shows the first
example from the full report and its notes. When the same note appears
at several sites with one code, the summary lists up to five shared
notes for errors and five for warnings, most frequent first. Each count
is the number of distinct visible source ranges for that severity,
code and note. The grouping keeps different JSON
Schema pointers separate. For example, three uses of an unchecked
`parse-long` result can lead back to the same initializer. Use
`check src --summary --origin unknown` to find expressions shared by
warnings without a known cause, then pass a location from the list to
`--related FILE:LINE:COLUMN`. Unknown origins and skipped
macros still count every visible diagnostic. Warning filters, baseline
details, source requirements and exit status are unchanged. Choose one
output mode per check from `--summary`, `--json` and `--sarif`, or omit
all three for the full text report.

For `TSP2531`, `TSP2345` and `TSP2554`, `--summary` shows the number of diagnostics, distinct files
and diagnostics with suggested edits for each reason. Copy a displayed
`--reason` filter to inspect that group. Use `--code TSP2531 --reason unclassified`
when no single cause was established. Each site counts once per diagnostic.
JSON reports and SARIF run properties expose the same counts under
`nullable-summary`, `argument-summary` and `arity-summary` respectively.
Only codes with matches have a summary. Without an explicit `--code`,
`--reason unclassified` retains its original meaning for `TSP2531`.
The offline summary uses `nullable_by_reason`, `argument_by_reason` and
`arity_by_reason`.

Use `--code TSP2345 --reason malli-regex` for mismatches traced to a Malli
regular expression and `--reason malli-instance` for class contracts.
A regex accepts a CharSequence, which need not be a String. An IPending
value may be a delay or a promise, but only the promise supports `deliver`
out of those two.

For text output, `--errors-only` selects errors and `--code CODE` selects an
exact diagnostic code. Repeat `--code` to select any of several codes.
Use `--focus PATH` to show diagnostics for one file or directory while
checking all configured sources. For example, `typespec check src --focus src/app`
uses types from all of `src` and displays diagnostics in `src/app`, excluding
`src/apps`. The filter compares the primary diagnostic path, so a related
location can point outside the selection. Relative paths use the project
root. The comparison normalizes `.` and `..` without following symbolic
links. Repeat `--focus` to include multiple paths.

Use `--related FILE:LINE:COLUMN` to find diagnostics that cite a location
in a note or an unknown origin. Copy the exact one-based start from the
text report, for example `--related src/lib.clj:4:11`. A primary location
alone does not match. Repeat the flag to include several sites. A diagnostic
appears once even if several notes match. Combine with `--focus src/client`
to see only callers in that directory. Local paths resolve from the project
root. A `classpath:` resource matches its exact reported name.

`--reason REASON` selects a diagnostic when its `reasons` includes the
exact label. For example, `--reason accumulator` selects warnings about
unchecked accumulators. Use `--reason integer-range --reason string-length`
to include either reason. A well-formed label absent from the report
matches zero diagnostics. Combine `--reason unknown --origin missing-extern`
to narrow compatibility gaps to those attributed to undeclared external calls.

A `key-presence` warning can arise even when both displayed maps list the
same required keys. If a closed Malli schema requires proof that there are
no additional keys, a related location points to the `true` in
`{:closed true}`. The note distinguishes a direct value, a callback result
and an element of a collection. An open map may satisfy the schema at
runtime even when its declared type cannot prove it.

Use `--code TSP8001 --reason unhandled-nil` for a non-exhaustive `case`
or equality-based `condp` that can receive nil. Use `--reason unhandled-value`
for missing non-nil values. A diagnostic can have both reasons. JSON and
SARIF result properties include `missing-cases` as a list of printed Clojure
literals. The list distinguishes nil from the string `"nil"`.
For example, `(condp = (read-mode) :ready 1 :waiting 2)` misses nil if
`read-mode` returns `(s/nilable #{:ready :waiting})`. A default branch or
a computed test prevents a missing-value report.

Mixed `case` labels can include nonnegative integers through 2147483647.
For example, `(case x 0 :zero :unknown nil)` misses `1` when the domain
is `#{0 1 :unknown}`. For mixed labels with negative integers the JVM
can dispatch equal Long and Integer values differently. Typespec keeps
the default branch reachable in that situation.

Use `--code TSP2345 --reason parameter-hint` for arguments that conflict
with a parameter type hint. A related location points to the hint on the
selected arity. For example, `0.1` is a Double and conflicts with
`^Float` even though Clojure's `float?` accepts both. Review the signature
and any Java calls before deciding whether to convert a value.

Use `--code TSP2345 --reason nullable-element` when a collection would
match if its elements could be nil. For a collection of strings this
includes `["ok" nil]`. Use `--reason collection-element` for incompatible
non-nil elements such as `12` in `["ok" nil 12]`. A related location
points to an example in a literal vector or to the source of the
collection when available. The original diagnostic stays on the argument.
These filters require a compatible collection kind and size.

Use `--code TSP2554 --reason callback-arity` to find calls and function
arguments that disagree with a Malli callback schema. For example,
`[:=> [:cat :any] :int]` requires one argument. If the parameter is
called as `(fallback)`, a review edit can change its inline input schema
to `[:cat]`. Check that the callers also supply zero-argument functions.
The edit leaves named schemas, typed parameters and commented input
vectors alone.

Use `--code TSP2531 --reason parse-failure` for nullable results of
`parse-long`, `parse-double`, `parse-boolean` and `parse-uuid`.
For a direct call with a possibly nil input, a review edit can wrap
the input in `some->`. For example, `(parse-long field)` becomes
`(clojure.core/some-> field parse-long)`. Use this when an absent field
should yield nil. The caller must still handle the nullable result.
With the same
code, `--reason optional-key` identifies optional Malli fields and
`--reason missing-extern` identifies a nullable `class` result whose input
comes from an undeclared external call. For a nullable one-argument
`keyword` conversion, `--reason untyped-parameter` points to a parameter
without an annotation and `--reason missing-extern` points to an external
call without a contract. Other nullable conversions use
`--reason keyword-conversion`. A string, symbol or keyword input always
produces a keyword.

`--reason nullable-return` selects nullable results linked to a project
function. The diagnostic points to its Malli return schema or definition.
If a `let` saves the result, a direct alias retains both the initializer
and the declaration location.

`--reason nullable-lookup` selects nullable results of `get` and `get-in`
without a default. A related location points to the key, index or nonempty
vector path. A lookup may also return a stored nil. Use `--reason stored-nil`
to find cases where a non-nil default cannot prevent that.

`--reason search-miss` selects potentially missing indices from
`clojure.string/index-of` and `last-index-of`. A successful search from
an offset proves that an unrestricted search of the same immutable string
for the same needle succeeds. A miss can leave earlier or later matches.

`--reason nullable-class` selects uses of `(class x)` where `x` may be nil.
For direct calls to `.getName`, `.getCanonicalName`, `.getSimpleName` or
`.getTypeName`, the editor can suggest `(clojure.core/some-> (class x) .getName)`
with the corresponding method. Review whether the caller can handle nil.
The edit evaluates the input once.

`--reason exception-message` selects nullable results of `ex-message`, including
values saved in locals. For direct calls, the editor can suggest an empty
string fallback when the expected type accepts it. Review the behavior for
empty strings before applying this edit.

For vector destructuring and positional reads such as `first` and
`second`, `--reason short-sequence` identifies a value that can be nil
because the input may end before its position.
`--reason nil-element` means the position exists and its element admits nil.
If both are possible, the checker leaves the cause unspecified.

For map destructuring with `:or`,
`--reason stored-nil` identifies a present entry that may hold nil.
When the default is a compatible non-nil literal, a review edit can
reuse it at the failing call. For example, `(take limit)` becomes
`(take (if (clojure.core/nil? limit) 10 limit))` for `:or {limit 10}`.
The explicit nil check preserves `false`. Computed defaults receive no edit.
It also covers `get`, keyword lookups and `get-in` with a nonempty vector path
when the fallback is known to be non-nil. For example, `(get {:n nil} :n 0)`
returns nil, and `(get {} :n 0)` returns zero.
Even without a default, a required key, an in-bounds vector index or a
successful `contains?` check can establish presence. For example,
`(get [nil] 0)` has reason `stored-nil` and `(get [nil] 1)` has reason
`nullable-lookup` when passed to `inc`.
`--reason nullable-default` identifies a default expression that can supply
nil when the entry is absent. The offline report summary groups
these diagnostics under `nullable_by_reason`. Older reports and cases
without a specific reason count as `unclassified`.

For `TSP210-01`, `--origin REASON` selects an exact `unknown-origin.reason`.
For example, `--origin missing-extern --origin missing-extern-var` selects
external calls and Var reads without declarations. Use `--origin unknown`
for checks with no single reliable source. When two to four branch locations
call the same undeclared external function, related notes can identify those
calls while the primary origin remains `unknown`. For a structured value,
two independent external inputs can also have related notes when the check
requires both missing types. Repeat the option to include any of
several reasons. Other filters apply to the resulting set. These options
also work with `--summary` and `--stdin`. The selected diagnostics determine
the examples, unknown origins and skipped macro groups shown. The report
includes the number of matches even when zero. Totals, source coverage,
trust counters, baseline comparisons and exit status still cover the
full check. For example, `check src --code TSP210-01` can show only
warnings and exit 1 because another code reported an error. JSON and SARIF
require the full diagnostic list and reject these display filters.

When a visible `TSP7031` reports a macro call whose body was skipped,
`skipped-macro` identifies the qualified macro on the diagnostic.
`macro-coverage.skipped` counts those calls and `by-symbol` ranks the macros by
call count, with the number of affected files. JSON and SARIF include this
summary even when the skipped results cause no unknown-type diagnostics.

Use `--require-sources` in CI. If `found` is zero, `check` exits with status
1 and adds `require-sources: true` to the source summary. Usage errors and
incompatible baselines keep status 2. To check an intentionally empty set,
omit this flag and select an existing empty directory or configure `:paths []`.

Use `--require-complete-sources` to exit with status 1 when coverage is
`partial`, including when part of a source directory cannot be scanned.
The failed gate adds `require-complete-sources: true` to the source summary.
Combine both flags when CI requires a nonempty and complete scan.

For a multi-line `let`, `letfn`, `do`, `binding` or `with-open` result,
a type mismatch can include a related location on the final expression.
For example, if `(inc (let [x :bad] x))` fails and the final `x` is on
a later line, the note points to that read. A `TSP210-01` warning can use
this hint when the origin is unknown. The hint does not identify a cause
or change the primary range, diagnostic ID or unknown-origin counts.

For a local with several possible sources, the warning can point back
to the expression that assigned the value. In
`(let [n (if p x y) alias n] (inc alias))`, if both `x` and `y` are
untyped, the note points to `(if p x y)`. The origin stays `unknown`.
Use `--related FILE:LINE:COLUMN` with the start of that expression to
find other diagnostics linked to it. A known origin takes precedence.

When `TSP210-01` includes the compatibility reason `unknown`, the JSON
diagnostic includes `unknown-origin`. A known origin gives a `reason` and
`file`, with a `range` when the position is available. It includes `symbol`
when it names a binding, reference, or call. The checker can trace a simple untyped parameter
(`untyped-parameter`), including a `defmethod` or a protocol implementation
without an input contract. A Java implementation parameter declared as
`Object` can be traced when the checker has no more specific type
(`java-object-parameter`). The checker can also locate a destructured parameter
without an input type (`untyped-parameter-pattern`) or a rest parameter without an element type
(`untyped-rest-element`). For explicit `t/unknown` inputs, the note points
to the parameter or rest parameter and reports `unknown-parameter-contract`
or `unknown-rest-contract`. For a reader function, the range points to the
opening `#(`, and the `symbol` distinguishes `%1`, other numbered arguments,
and `%&`. The spellings `%` and `%1` share one origin. If a local binding
uses a named Spec whose definition is unavailable, `missing-spec-definition`
points to the binding and gives the name of that Spec. When `s/fdef`
references an unavailable return Spec, callers point to the `:ret` value
in the declaration. The checker can locate a parameter field introduced
by `:keys` or `:keys!`
when the parameter pattern supplies the shape and leaves the field untyped
(`untyped-destructured-field`). When an inferred return depends on a single
untyped parameter or rest element, a caller can see its location in the
function definition, including across namespaces. An unknown field value
in a `deftype` or
`defrecord` method can point to the field declaration
(`unknown-instance-field`). The checker can also trace a call with no available
declaration or callable type (`missing-extern`, `missing-contract`,
`unresolved-call`), an external Var reference with no available declaration
(`missing-extern-var`), or a skipped macro (`unsupported-macro`). An external
contract with an explicit `t/unknown` return type points to its declaration
(`unknown-extern-return`). The origin includes the contract file or classpath
resource and, for a namespace sidecar, the position of the declared Var. An
explicit `t/unknown` return in `:t/sig` points to that signature
(`unknown-return-contract`). If a recursive call needs a return type before
inference finishes, `recursive-return` points to the parameter vector of
the called arity. When inference finishes with an unknown result and
cannot isolate a single cause inside a stable unannotated function,
`unresolved-inferred-return` points callers to that arity's parameter
vector. Check the body or add a return contract there. A more specific
origin takes precedence. If the caller might get its result from two
different unresolved functions, the origin stays `unknown`.
For a stable unannotated `defn`, a plain tail call
such as `(defn code ([] (code 1)) ([x] 42))` can use the inferred return
of the other fixed arity. Chains that cycle without a known return, shadow
the function name or require checking a parameter hint remain conservative.
A standard function with a direct call rule can report `missing-core-function-signature`
when its use as a value requires a signature the checker lacks. For a Var
defined in the checked source, an unknown value or call result can point to its initializer
(`missing-source-var-type`) or its multimethod declaration
(`missing-multimethod-signature`). A protocol method without a checked
return contract for the called arity can point to its declaration
(`missing-protocol-return-contract`). If a Var may be unbound, downstream
diagnostics can trace to the same read that reports `TSP721-01`
(`possibly-unbound-var`). If `alter-var-root` passes an unknown root value
to its callback and the Var is known, the diagnostic can point to the Var
reference at the update (`unknown-var-root`). A read of a dynamic Var without
a known value type can point to its declaration (`untyped-dynamic-var`). Reads
through `var-get` and `deref` can also retain these origins when the Var is
known. An opaque `deref` or `vswap!` input can retain its origin. An atom
initialized to `nil` without a content contract can point to the `atom`
constructor when the checker cannot verify a later read or write
(`untyped-atom-content`). When the checker can trace the value to a
`volatile!` without a content contract,
it points to that constructor (`untyped-volatile-content`). A `t/volatile`
contract supplies an invariant content type. For Java
interop, the checker can trace the origin of an unknown receiver or point to
the member access (`unknown-java-receiver`). It can also show when candidate
overloads give different return types (`ambiguous-java-return`) or when a JVM
contract is unavailable (`unresolved-java`). Known origins follow values
through sequence element reads and key lookups. Invoking an opaque callback
through `map`, `mapv`, or `juxt` can retain an origin in its result. A composed
function with a single opaque outermost stage can retain that stage's origin. An
unchecked transducer can point to the untyped parameter or external call
that supplied it. A lookup in an open map
without a known value type for the key can point to that key
(`unknown-map-key`), including when a guard establishes that the key's value
is present, `get` reads a known non-keyword key from a `map?` value, or a
numeric step in `get-in` reads a key from an open map.
`update-keys`, `update-vals`, and `reduce-kv` can carry the known origin of an opaque
receiver into the callback. For a plain `map?` receiver, the diagnostic can
point to the receiver's missing key or value type (`missing-map-key-type` or
`missing-map-value-type`). An `s/map-of` contract can supply both types.
When a computed lookup with `get` or `get-in` reaches a named Spec
that declares only `map?`, `missing-map-value-type` can point to the
declaration, including through aliases and a nilable wrapper. A competing
unknown default keeps the result unlocated.
If only one untyped input prevents checking a `merge` or `merge-with`,
the warning can point to that input. With `(merge {:id 1} x)`, the
value of `:id` can also point to `x` because it may overwrite the field.
A later required `:id` replaces that value. Multiple competing sources
stay unlocated.
An accumulator warning from `reduce` or `reduce-kv` can include a note about
an unknown reducer return type or a stability proof that reached the analysis
budget. When the return type's origin is known, the note points to that source.
If a later check needs the result, its warning can point to the same missing
contract or untyped reducer. Competing unknown sources stay unlocated. When
inference runs out of iterations, the result points to the reducer expression
(`reduction-analysis-budget`). The accumulator warning remains separate.
If loop inference reaches its iteration limit, downstream warnings can point
to the `loop` token (`loop-analysis-budget`). Warnings that trace to that
same loop share one origin in the summary.
A keyword used as a callback can point to the keyword itself when its input
type is unknown and the checker has no earlier origin (`unknown-keyword-receiver`).
For a configured Malli endpoint, a missing annotation points to the parameter
or destructuring pattern. An unreadable schema points to the annotation
(`unresolved-malli-schema`). For a map field, tuple slot or collection element,
the location can be in a separate registry file. If the endpoint contract omits
`:read-schemas? true`, the annotation is marked `malli-schema-reading-disabled`.
When a large schema exhausts the expansion budget, the reader can still
recognize built-in keyword types and core predicates in sibling fields.
Further nested forms and named references can remain unknown.
For a `:setting-accessors` macro, `unresolved-setting-getter` and
`unresolved-setting-setter` point to the custom accessor, base or type
when the return type is unknown. If type reading is disabled,
`setting-type-reading-disabled` points to the setting name. Enable
`:read-types? true` for supported built-in types or declare an explicit
return contract for a custom accessor.
An existing input origin can also follow a keyword called through a local
binding or a function returned by `juxt`.
When `get` or `get-in` cannot resolve a computed key on a known map, the
diagnostic can point to that key (`unresolved-map-path-key`). A computed
index into a known vector can be located in the same way
(`unresolved-vector-path-index`).
When `select-keys` cannot determine which keys to select from a known map,
the diagnostic can point to an untyped selector or to the expression that
supplies the keys (`unresolved-map-selection`). If the receiving contract requires
a selected key, the diagnostic can trace uncertainty about its value and presence
to the same source in the input map.
For a map with a complete set of keys, `get` and `get-in` can use the types
of the possible fields and the default even if the key is computed.
On a vector with a known element type, `get-in` can likewise use the
element type for a computed index and keep the default for a missing index.
A check for `Sequential` can preserve the source of an unknown
value while narrowing its JVM type. An unknown arithmetic result can point to
an operand's origin when all still-possible overloads depend on that same
unknown source.
Checks for `comp` and `partial` can show where an unknown function or
composition input came from. A later use of a partially applied function can
also point to a shared source in its captured arguments or to the original
function value whose signature is unknown. Collection comparisons can trace
homogeneous elements and collections with up to 64 fixed positions. For these
positions, the checker attributes the diagnostic when
all unproved positions point to one source. A map comparison can identify a
shared source for unknown values in up to 64 known fields, or for the key and
value types of `s/map-of`. The checker attributes the diagnostic to that source
only if the rest of the map satisfies the contract, which can be a map or a
nilable map. It can also trace a shared source through nested maps and
collections by inspecting up to 64 components and checking the whole structure.
When a conditional returns different shapes, the checker can attribute the
diagnostic to a shared source if every alternative satisfies the rest of the
contract. It considers up to four sources and requires exactly one to explain
the incomplete comparison.
When a callback rejects an argument, a later use of the unchecked result
can point back to that argument (`callback-argument-mismatch`). For
`(inc ((fnil inc 0) "oops"))`, fix the string passed to the inner call
first. When only one input lacks type information, the result can carry
that input's origin instead.

An unresolved unqualified symbol used as a value points back to the
read (`unresolved-value`). For example, in `(let [n missing] (inc n) (dec n))`
both warnings point at `missing`. This alone cannot prove the program
has an unbound symbol. A macro can introduce bindings the checker cannot see.
In `(if p x (if q 1 2))`, the two numeric alternatives preserve the
location of an untyped `x`. The checker reports
`{"reason":"unknown"}` when it cannot trace one source reliably, for example
after joining values from different sources.

`unknown-summary` counts visible unknown diagnostics, lists their known
origins with a `count` per location, and reports the number `unlocated`.
`by-reason` ranks known causes by diagnostic `count` and includes the number
of distinct `origins` per cause. The text report shows up to five causes
when more than one is known.
`missing-external-declarations` groups missing external Vars and `skipped-macros`
groups skipped macros by qualified symbol when they affect more than one
location. Each entry has a diagnostic `count` and a count of distinct
`locations`. Use `:macro-contracts` to describe supported macro forms.
For example, a macro that evaluates its arguments and returns a string can
use `{:shape :expression-args :sig [string? & any? :-> string?]}` when it
requires a string as its first argument.

For a logging macro that delegates to Clojure `format`, configure the
zero-based index of the template in its arguments. For example, the level
comes first in `(app.log/logf :info "%d" n)`.

```clojure
{:macro-contracts
 {app.log/logf {:shape :expression-args :evaluation :conditional
                :format {:index 1 :literal-message? true}}}}
```

This checks the template against the remaining arguments when the template
is known. With `:literal-message? true`, a lone string literal at that
position is logged verbatim. Omit the flag for macros that always format
the string.

Set `:throwable-first? true` inside `:format` for macros that accept an
exception before the template. In `(app.log/logf :error ex "%d" n)`, the
checker shifts the template index from 1 to 2 only when `ex` is known to
be a non-nil `Throwable`. The exception overload always formats its message,
so `(app.log/logf :error ex "%d")` reports a missing argument even with
`:literal-message? true`.

A wrapper that prepends a constant level inherits the adjusted
index. If the wrapper supplies the template itself, only the caller's
expressions are checked. Use `:ret` to describe the return value if known.
The `:format` option cannot be combined with `:sig`.

The text report prints notes at known origins and lists up to five repeated
origins, five missing external declarations, and five skipped macros in the summary. SARIF
includes the origin as a related location and
carries the summary in the run's `properties`. Diagnostic IDs, severities,
and `reasons` keep their usual meaning for baseline and warning filters.

`watch` checks once at startup and again after changes to source files,
sidecars, configured extern files, or project configuration. In JSON mode
each check is one line. `watch` reuses parsed sources while their bytes stay
unchanged. With incremental checking enabled, it also reuses dependency
scans while the relevant source bytes and namespace visibility stay the same.
Both `check` and `watch` report source syntax errors as `TSP9005`
and unreadable sources as `TSP9006`, then check the remaining files. Files
with malformed UTF-8 are listed as `invalid-source-encoding`. A literal
Unicode replacement character in valid UTF-8 is accepted. A syntax
error can point to a duplicate map key, set member or invalid literal. When
the reader omits coordinates, the diagnostic uses the start of the failing
form when available. The JVM regex compiler checks literal patterns even
in discarded forms and unselected reader-conditional branches. A malformed
regex literal produces `TSP9005`. A string passed to `re-pattern` is not a
reader literal of this kind. A baseline comparison requires a complete source scan. Configuration read failures produce an
`error` string in `watch`.
With OpenJDK's polling WatchService, `watch` adapts the polling interval to
the time needed to scan project inputs and slows down during idle periods.

With `type-at --stdin`, the location's file is read from a UTF-8 buffer.
The checker resolves types against the rest of the project, including for a
file that has yet to be saved. `file_sha` identifies the supplied bytes.
For a local binding, Var, or named Spec with a known declaration at the
cursor, `type-at` JSON includes `definitions` with the declaration names,
files, and ranges. Named Specs can be followed from qualified keys in map
literals and from references inside declarations.
On a call head with a known signature, `callable` gives the name, signature,
and range of the callable. The `type` field still describes the expression.
Hover can use complete top-level forms before a reader error in the requested
file or an open dependency buffer. JSON includes `partial: true` when project
sources could only be read in part.

`typespec serve [paths] [--root dir]` keeps a checker process open for editors.
Send one JSON object per line and read one response per request. Each response
adds the request's `id` to the corresponding command's JSON payload. Close
stdin to stop the session.

```json
{"id":1,"command":"check"}
{"id":2,"command":"type-at","file":"src/app/p.clj","line":14,"column":9}
{"id":3,"command":"check","file":"src/app/p.clj","text":"(ns app.p)\n(inc :wrong)"}
{"id":4,"command":"check","buffers":{"src/app/p.clj":"(ns app.p)","src/app/view.clj":"(ns app.view (:require [app.p]))"}}
```

Both commands accept unsaved source text. Send one buffer as `file` and
`text`, or use `buffers` to map several project paths to their current text.
For `type-at`, `file` identifies the source under the cursor. A buffer
request checks the supplied files together with the project's saved sources.
It skips baseline comparison and disk cache publication. An invalid request
returns an `error` string and the session continues.

`typespec check --stdin src/app/input.clj --json` reads one buffer from standard
input under the given file name. The named file can be new or already saved.
The checker uses the project's saved sources for the rest of the check.
Additional positional paths select those saved sources. The buffer uses the
same in-memory check policy as `typespec serve`.

`typespec lsp [paths] [--root dir]` starts a Language Server Protocol
server over standard input and output. Configure the editor to launch
`java -jar /path/to/typespec.jar lsp`. It uses one workspace root, tracks
range changes in open `.clj` and `.cljc` documents, and provides hover,
go to definition, find references, document highlights, a symbol outline, and document diagnostics.

Hover, signature help, inlay hints and document highlights share one
analysis of the open file. The server revalidates project inputs before reusing rendered
text and positions. It keeps one document, with up to 8,192 entries per
view and 524,288 UTF-16 code units of hover and signature text combined.
Documents larger than 65,536 UTF-16 code units use separate single-position
queries for hover and signature help. Hovers with branch refinements also
use a separate query.

Enable **inlay hints** in your editor to see inferred types after local names
and destructured bindings in an open file. In `(let [n (inc 1)] n)`, the
editor can show `: int?` next to the first `n`. The hint leaves the source
unchanged. Scalar literals show their wider type. Use hover for detail.
Typespec skips bindings with explicit Java hints, names starting with `_`,
unknown types and labels longer than 64 characters.

Request completion after the colon in `(: user)`, `(get user :)` or
`(get-in state [:user :])` in an open document. Typespec offers known
keyword fields of the receiver, showing their types and whether they are
required. Keys present in just some branches of a union are optional.
Field suggestions also work with `find`, `contains?`, `select-keys`, `dissoc`,
`assoc`, `update`, `assoc-in` and `update-in`. In `(update-in state [:user :`
you can pick a field of `:user` before typing the update function.
Use `::alias/` to filter qualified keys by a namespace alias. Selecting a
field replaces the keyword at the cursor. Completion can temporarily close
open delimiters without changing the document or its diagnostics. While you
edit one keyword the server can reuse its last list of fields and display
types. It rechecks the other inputs and recomputes the edit range and
prefix filter on every request.

For string keys, put the cursor inside a pair of quotes on one line.
Given `(def row {"display name" "Ada"})`, completing `(get row "dis|")`
inserts `display name` between the quotes. The edit replaces the whole
string content, including any suffix after the cursor, and escapes
quotes, backslashes and line breaks in the key.

Inside a map binding, request completion at the cursor `|` in
`(let [{:keys [id |]} {:id 1 :name "Ada"}] ...)`. The server offers
`name` as a local symbol, with the field type. It skips names already
bound directly in the same pattern, including the `:as` alias. For a
field `:account/id`, use `:keys [account/id]` or `:account/keys [id]`.
A qualified directive such as `::a/keys` uses the namespace alias in
the current file. A field must have a name usable as a local symbol.
Use `:strs [|]` for string keys and `:syms [|]` for symbol keys. Given
`{"age" 1 :active true 'account/id 2}`, `:strs` offers `age`, `:keys`
offers `active` and `:account/syms` offers `id`. Names such as `"first name"`
need an explicit binding, for example `{first-name "first name"}`.

Use the editor's **Show Signature Help** command inside a call in an open
buffer. Typespec lists the available signatures and highlights the current
parameter. For example, in `(-> "abc" (subs 1))` the cursor on `1` selects
the second parameter. The checker accounts for the value passed by the
threading macro. Argument count selects the arity. When signatures
tie, the editor can highlight the first overload that accepted the checked
arguments. For example, `(inc 1.5)` selects the `number?` parameter. All
signatures remain visible in declaration order. If the checker cannot
choose, observations disagree, or the cursor has moved to another argument
beyond the checked call, the editor falls back to argument count.
The server leaves automatic trigger characters unset so typing spaces
does not request a project check.
Moving between calls in a cached document can reuse signature
labels. The server revalidates the project inputs as for diagnostic pulls
and selects the overload and parameter again at the new cursor position.
For an unfinished call such as `(subs "abc" `, signature help can supply
missing closing delimiters at the end of the buffer for that query only.
The ordinary reader must accept the completed form. Diagnostics still
report reader errors in the original buffer.
When Typespec can locate the source of an unknown type, the editor receives
a related location on `TSP210-01`. For example, a warning on `(inc x)` can
link back to the untyped parameter `x` in the function declaration.
Find references uses the current buffers and saved project sources for Vars
and qualified Spec keywords. It distinguishes lexical bindings that share a
name. Clients can request the declarations alongside their uses.

Document highlights (`textDocument/documentHighlight`) mark uses and
declarations of the same local, project Var or registered Spec keyword in
the current file. A shadowing binding has its own group. Moving the cursor
can reuse up to 8,192 positions from the last document after project inputs
have been revalidated.

Expand selection (`textDocument/selectionRange`) walks from a token through
its enclosing forms for each cursor. It uses the buffer or saved file alone.
Complete forms before a reader error remain available. Outside a form the
selection stays at the cursor.

The outline lists declarations from the current buffer, including complete
forms before a reader error. Workspace symbol search includes saved sources
and open buffers and accepts namespace-qualified names. Positions use UTF-16.
The editor's workspace root is used unless `--root` is supplied.
Set `initializationOptions.hoverRefinements` to `true` to show which
predicate narrowed a type, on which branch, and where the narrowing occurred.
Set `init_options = { hoverRefinements = true }` in the Neovim client config.
Hover shows `Partial project analysis` alongside a type when project source
files are incomplete or unreadable.
While an open buffer has a reader error, diagnostics keep TSP9005 and
check complete top-level forms before the error. Their declarations remain
available to other files. Forms from the failing expression onward are
omitted until the source parses. The server withholds quick fixes during
reader errors and rechecks the project after repair. CLI checks continue
to skip malformed files as a whole.
Editors can send the previous diagnostic result ID to receive a short reply
when the document's diagnostics are unchanged. Editors that support related
document diagnostics also receive updates for other open files when their
diagnostics change. A workspace diagnostic pull also reports issues in saved
files that are closed in the editor. It returns short replies for unchanged
reports and clears issues that the current project check has resolved.
For a single document in a project with at least 32 files, the server
can stop checking bodies after the requested file. It still reads all files
and indexes declarations and private call sites across the project. Workspace
pulls and requests for related documents use a complete check. A later
request outside the checked range triggers a new check.

In projects with at least 64 files, the server can reuse guard proofs and
their diagnostics while editing a trailing standalone expression. This
also works in the first file. Changing a definition rechecks the proofs.
For a document at position 64 or later, the server can also reuse earlier
body checks. Diagnostics
and document views keep separate results. Hover, signatures, inlay hints,
highlights and key completion can share earlier checks when the same
set of at least 64 files is selected. The server still computes completion
items for each new key position using the current buffer. For example,
changing `(inc 1)` to `(inc "bad")` after the last definition still checks
the entire edited file. Typespec compares the original declarations and
their locations, checks the other files and project inputs, and rebuilds
the environment. This optimization covers literals, literal collections
and selected core operations. It also covers nested `let` expressions with
simple names, flat vectors and flat `{:keys […]}` patterns. A local that
shadows a core operator, a default expression in `:or` or an initializer
that calls a project function can require a fresh check. A single-expression
function with simple parameters and an explicit primitive result in
`:t/sig` or `s/fdef` can also use this path. The definition is still checked
against its contract. Changes to a signature, an inferred return, a guard,
a map update or a call to a project function normally require rechecking
earlier bodies. Each of the two caches retains one bounded set of earlier results.

Adjacent diagnostic pulls already in the request queue share one project
check before the next buffer change. The server can also reuse the last
diagnostics in memory across separate pulls. It rechecks the contents of
open buffers and saved files, project settings, dependency sources, external
contracts and classpath inputs before reuse. For undo and redo, the server
keeps up to four recent single-document reports, with at most 256 diagnostics
each. It matches the whole project and checks for path aliases before
restoring one. Workspace and related-document requests never use this
document history. The server skips this cache for source
scan or read failures, effect analysis, unsupported class loaders and checks
using the incremental disk cache. Canceled queued
requests skip analysis. Running requests stop at the next checkpoint when
every request sharing the analysis has been canceled.

To limit editor memory use, try
`java -Xmx384m -XX:+UseParallelGC -XX:ActiveProcessorCount=6 -jar /path/to/typespec.jar lsp`.
For a smaller heap try `-Xmx320m` with `-XX:NewRatio=4`. The heap limit
excludes native memory. Increase it if the project needs more space.
Keep normal tiered compilation for long sessions. Limiting compilation
to tier 1 slowed repeated requests in our
[editor measurements](../dev/cold-check/RESULTS.md#language-server-heap-settings).

[Language Server Protocol 3.17](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/)

Clients that advertise `textDocument.diagnostic.dataSupport` receive
`reasons`, `missing-cases`, `type-path` and `binding-path` in
`Diagnostic.data` when available. Document and workspace pulls use the
same values as the JSON report. Clients can display these details without
enabling edits.

The server offers a quick fix when the client supports diagnostic data,
code action resolution, and versioned workspace edits. Selecting the fix
rechecks the current project in memory. The editor receives the verified
edit with the version of the open document. To enable versioned edits in
Neovim, set `capabilities.workspace.workspaceEdit.documentChanges = true`
in the Typespec client configuration.

`contracts-diff` checks public callable contracts and named `s/or` tags
between two source roots. A breaking change exits with status 1.
Inconclusive comparisons are reported in `changes`. The report includes
declarations, known uses, and paths through referenced specs.
[Compatibility rules and exit statuses](../features/F723-public-contract-compatibility.md)

The coverage report distinguishes visited expressions, observed types,
checked obligations, and trust. It includes diagnostics captured before
suppression and exposes skipped macros, unreadable files, and unsupported
syntax as source gaps. The percentage is available when all classified
expressions have observations and no source gaps remain.
[Coverage metric](../features/F810-type-coverage.md)

```json
{"version": 1, "diagnostics": [
  {"id": "e3f1…", "code": "TSP7023", "severity": "warning",
   "file": "src/app/files.clj", "range": {"start": [14, 3], "end": [14, 15]},
   "file_sha": "9ac2…", "message": "reflective call, but f is known to be java.io.File",
   "fixes": [{"title": "Add hint ^java.io.File", "risk": "safe",
              "edits": [{"range": {"start": [14, 13], "end": [14, 13]}, "text": "^java.io.File "}]}]}],
 "trust": {"cast": 0, "any": 0, "ignore": 0}}
```

- Ranges are 1-based with exclusive ends and UTF-16 columns. A diagnostic ID depends on its path, range, code, and message. The `file_sha` on a diagnostic with edits hashes the exact checked file bytes.
- `type-at --json` can include `refinements` with the test location, branch, field path, narrowed type, and checked or trusted proof. A refinement follows a stable value and its aliases through reachable branches. [Refinement evidence](../features/F251-refinement-evidence.md)
- `type-path` lists map keys and vector indexes leading to a mismatch in a recursive type or a nested platform-nil mismatch. With an inline literal, the range points to the mismatched value.
- `related` links to other source ranges. For a map built by a function such as `assoc-in`, a type mismatch can point to the field’s Spec and show the failing path, for example `[:user :id]`. `reasons` lists incomplete checks such as unknown inputs.
- Apply a fix using the hash from the preview. The command verifies the edit in memory and publishes one file atomically after matching the input source snapshots. It accepts a unique `safe` fix. `review`, `stale`, `not-found`, and `rejected` exit with status 1.

**Sources for agents, in order of trust:**

1. FHIR Schema (generating key types for Aidbox resources);
2. existing spec and malli definitions;
3. test traces (recorded actual values → draft);
4. code and docstrings.

Use `check --json` and `type-at --json` to inspect diagnostics, source ranges, and types. Preview a safe fix before applying it.

`:t/pure true` on a named function checks immediate effects and effects carried by its result. The effect report separates execution from realization and records possible exceptions separately. Trusted declarations for external Vars show up in `trusted-externs` and in the summaries that use them. [Effects and purity](../features/F450-effects-and-purity.md)

---

## 9. Optional extensions (ideas from OCaml / F#)

The foundation is **TypeScript**, and we stick to its ideas as much as possible. The ideas below are **optional** extensions. Each one is enabled by a flag in `typespec.edn` and is mapped to its closest TS counterpart, so we stay within the TS model.

| Idea | From | Closest in TS | Flag |
|---|---|---|---|
| Types from external schemas | F# type providers | `.d.ts` codegen (openapi-typescript) | `:schema-provider` |
| Value tags | F# units of measure, OCaml phantom types | branded types `string & {__brand: "PatientId"}` | `:brands` |
| Open maps with a row tail | OCaml row polymorphism | generic `T extends {id: string}` → `T` | `:rows` |
| Counterexample for a missing case | OCaml exhaustiveness | `never` check in `switch` | `:exhaustive-examples` |
| Error-tolerant analysis for IDEs | OCaml Merlin | tsserver | — (part of LSP) |

**Type providers.** `schema generate` compiles local JSON Schema snapshots pinned by SHA-256 into an EDN artifact. `schema verify` and `check` verify the pins and artifact before using generated types. JSON diagnostics link a Clojure error to the corresponding schema pointer. [Setup and supported vocabulary](../features/F150-schema-providers.md)

**Brands.** Set `{:brands true}` in `typespec.edn` to use nominal scalar types in `:t/sig`, externs, sidecars, and explicit cast directives. A qualified key in a sidecar can name a brand. Conflicting scalar bases for the same brand ID give `TSP290-01`.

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
{:t/sig '(t/all [(m :< (s/keys :req [:db/id]))] [m :-> (t/row-assoc m :db/version int?)])}
```

**Counterexample in exhaustiveness errors.** The error shows a concrete missing case: `TSP8001: case is not exhaustive, e.g. "inactive"`, and for nested maps, `{:status "active" :kind nil}`.

**Not adopted:** full Hindley–Milner inference without signatures (contradicts "signatures at boundaries" and works poorly with maps and macros); functors and GADTs (complexity without payoff for Clojure applications).

---

## 10. Diagnostic codes

Numbers match TypeScript only where the meaning matches.

| Code | Meaning |
|---|---|
| `TSP2304` | no type for a qualified key |
| `TSP2305` | the Var does not exist in the namespace or is private |
| `TSP231-01` | invalid or unresolved generic upper bound |
| `TSP232-01` | invalid associated type, receiver, slot, or method declaration |
| `TSP2322` | value is not assignable to the declared type (also: hint contradicts the type) |
| `TSP2339` | missing key or unsupported path write. For `assoc-in` and `update-in`, a zero-based path index identifies the step where `sequential?` still permits a list. |
| `TSP2345` | argument is not assignable to the parameter |
| `TSP2353` | unknown key in a map literal |
| `TSP2531` | value may be nil |
| `TSP2554` | wrong number of arguments. For inline callback arity errors, a note can point to the external declaration or the Malli parameter schema. A direct call to a Malli callback parameter can point to the same schema. |
| `TSP2578` | unused `t/ignore` |
| `TSP2678` | a `case` clause that can never match. A related note identifies the dispatch binding or source function when known. |
| `TSP2741` | required key is missing |
| `TSP2790` | two declarations of one signature disagree (`t/sig`, `s/fdef`, sidecar, hints) |
| `TSP250-01` | truthy result does not prove the declared guard type |
| `TSP250-02` | falsy result does not exclude the declared guard type |
| `TSP250-03` | invalid guard declaration or unsupported proof |
| `TSP260-02` | runtime Spec evidence is unavailable or the registration can change |
| `TSP270-01` | invalid map type operator arity or nonliteral key |
| `TSP270-02` | key is absent from the declared map shape |
| `TSP270-03` | unsupported map shape, conflicting fields, unresolved or cyclic map reference, or resolution limit |
| `TSP271-01` to `TSP271-03` | invalid mapped fields, unsupported source or target collision, or expansion limit |
| `TSP272-01` to `TSP272-03` | invalid conditional or projection, unresolved operand, or resolution limit |
| `TSP273-01` to `TSP273-03` | invalid string template, nonfinite operand, or expansion limit |
| `TSP280-01` | unsupported or unproven `t/satisfies` contract |
| `TSP280-02` | malformed or conflicting literal directive |
| `TSP295-01` | recursive spec cycle without a structural transition |
| `TSP295-02` | recursive spec lacks a proven finite base |
| `TSP311-01` | malformed row edit or generic parameter without a proven map bound |
| `TSP330-01` | collection length does not satisfy the declared bounds or tuple length |
| `TSP330-02` | constant `nth` index may be out of bounds without a default, or `pop` has a known empty vector alternative |
| `TSP350-04` | `empty` on a known native record throws (opt-in) |
| `TSP410-01` | the length or positions of an `apply` tail could not be verified |
| `TSP410-02` | matching overloads have no proved common return, or the implementation exceeds the overload checking budget (opt-in) |
| `TSP420-06` | `binding`, `with-bindings`, `with-bindings*`, `set!` or `var-set` targets a non-dynamic Var. The check uses project declarations and the pinned standard library catalogue. For source Vars it links to the declaration. |
| `TSP420-02` | invalid `try` clauses, `recur` across a cleanup boundary (including `binding`, `locking`, and nonempty `with-open`), or a non-tail `recur` in a condition, binding initializer, intermediate body expression, earlier `and` or `or` operand, `recur` argument, `time`, or `with-out-str` |
| `TSP430-01` | method or arity conflicts with its protocol declaration |
| `TSP430-02` | an implementation is missing a protocol method or arity |
| `TSP430-03` | missing method contract, unresolved extension, or unproved receiver dispatch |
| `TSP440-01` | no exact multimethod registration or default covers a known value in the selected source snapshot (opt-in) |
| `TSP440-02` | different files register the same literal multimethod dispatch value (opt-in) |
| `TSP440-04` | multimethod dispatch, registration, or finite input domain is unresolved (opt-in) |
| `TSP450-01` | invalid purity claim or trusted effect declaration |
| `TSP450-02` | immediate or latent effect violates a purity claim |
| `TSP450-03` | purity claim depends on unproved effects |
| `TSP510-01` | JVM class or a dependency in the member contract is unavailable (opt-in) |
| `TSP510-02` | JVM metadata cannot be read because of class format, version, access, or linkage (opt-in) |
| `TSP2791` | `types.edn` entry is not a subtype of the `s/def` |
| `TSP7010` | strict mode: a public function has no signature |
| `TSP7020`–`TSP7026` | hints and interop (section 4.2) |
| `TSP7031` | unknown macro. Use a supported `:lint-as` rule or `:macro-contracts` entry. |
| `TSP721-01` | the root of a declared Var may be unbound at this read |
| `TSP722-01` | incompatible spec declarations share a name across files |
| `TSP8001` | `case` or `condp` is not exhaustive. Look for a related binding or source function behind the missing value. |
| `TSP8002` | an assertion tests a predicate function itself or compares a single value |
| `TSP8003` | duplicate `case` constant, including a repeated member of a group. A related note points to its first occurrence. |
| `TSP9001` | form is not a type |
| `TSP9002` | warning: a spec the checker cannot read (a custom predicate), treated as `t/unknown` |
| `TSP9005` | source syntax error |
| `TSP9006` | unreadable source file |
