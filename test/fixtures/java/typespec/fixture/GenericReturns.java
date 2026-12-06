package typespec.fixture;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import org.jspecify.annotations.NonNull;
import org.jspecify.annotations.NullMarked;
import org.jspecify.annotations.NullUnmarked;
import org.jspecify.annotations.Nullable;

public final class GenericReturns {
    public enum Choice {
        PRESENT;

        public static final Choice ABSENT = null;
    }


    public static String valueFromOptions(java.util.Properties options) {
        return "properties";
    }

    public static int valueFromOptions(java.util.Map<?, ?> options) {
        return 42;
    }

    public static @Nullable String nullableText;
    public static @NonNull String presentText = "ready";
    public @Nullable String nullableLabel;

    public static Runnable anonymousRunnable() {
        return new Runnable() {
            public void run() {}
        };
    }

    static {
        if (Boolean.parseBoolean("true")) {
            throw new AssertionError("Static analysis must not initialize this class");
        }
    }

    public static class Fluent {
        static {
            if (Boolean.parseBoolean("true")) {
                throw new AssertionError("Reading class bytes must leave the class uninitialized");
            }
        }

        public Fluent again() {
            return this;
        }

        public final Fluent finalAgain() {
            return this;
        }

        public Fluent maybe(boolean missing) {
            return missing ? null : this;
        }

        public int size() {
            return 1;
        }
    }

    public static final class NullFluent extends Fluent {
        @Override
        public Fluent again() {
            return null;
        }
    }

    public interface Provider<T> {
        default T fromInterface() {
            return null;
        }

        default Iterator<T> values() {
            return Collections.emptyIterator();
        }
    }

    public interface Intermediate<U> extends Provider<U> {}

    public abstract static class Base<B extends Base<B>> {
        public B settings(Object ignored) {
            return null;
        }

        public Base<B> baseView() {
            return this;
        }

        public <B> B methodVariable() {
            return null;
        }

        protected Object build() {
            return null;
        }
    }

    public abstract static class Middle<M extends Middle<M>>
            extends Base<M> implements Intermediate<M> {}

    public static final class Product {}

    public static final class Builder extends Middle<Builder> {
        @Override
        public Product build() {
            return new Product();
        }
    }

    @SuppressWarnings("rawtypes")
    public static final class Raw extends Base {}

    public static class GenericList<E> implements Provider<List<E>> {}

    public static final class NamedList extends GenericList<String> {}

    @SuppressWarnings("rawtypes")
    public static final class RawList extends GenericList {}

    public static final class ProductMap extends HashMap<String, Product> {}

    public static Builder builder() {
        return new Builder();
    }

    public static ProductMap products() {
        return new ProductMap();
    }

    public static @Nullable String maybeText() {
        return null;
    }

    public static @NonNull String text() {
        return "ready";
    }

    public static @Nullable Object maybeObject() {
        return null;
    }

    public static String @Nullable [] nullableArray() {
        return null;
    }

    public static @Nullable String[] nullableElements() {
        return new String[] {null};
    }

    @NullMarked
    public static List<@Nullable String> nullableLabels() {
        return java.util.Arrays.asList("ready", null);
    }

    @NullMarked
    public static List<String> labels() {
        return List.of("ready");
    }

    @NullMarked
    public static List<String> mutableLabels() {
        return new ArrayList<>(List.of("ready"));
    }

    public static List<Integer> integerValues() {
        return new ArrayList<>();
    }

    public static String boxedInteger(Integer value) {
        return String.valueOf(value);
    }

    public static String boxedDouble(Double value) {
        return String.valueOf(value);
    }

    @NullMarked
    public static java.util.Queue<String> textQueue() {
        return new java.util.ArrayDeque<>();
    }

    public static java.util.Queue<Integer> integerQueue() {
        return new java.util.ArrayDeque<>();
    }

    @NullMarked
    public static java.util.Deque<String> textDeque() {
        return new java.util.ArrayDeque<>();
    }

    @NullMarked
    public static java.util.Deque<@Nullable String> nullableDeque() {
        return new java.util.LinkedList<>();
    }

    @NullMarked
    public static java.util.concurrent.BlockingDeque<String> textBlockingDeque() {
        return new java.util.concurrent.LinkedBlockingDeque<>();
    }

    public static java.util.concurrent.BlockingDeque<Integer> integerBlockingDeque() {
        return new java.util.concurrent.LinkedBlockingDeque<>();
    }

    public static List<CharSequence> characterSequences() {
        return new ArrayList<>();
    }

    public static List<Float> floatValues() {
        return new ArrayList<>();
    }

    public static List<? extends CharSequence> wildcardLabels() {
        return List.of("ready");
    }

    public static @Nullable List<@Nullable String> nullableList() {
        return null;
    }

    @NullMarked
    public static Map<@Nullable String, @Nullable String> nullableEntries() {
        Map<@Nullable String, @Nullable String> entries = new HashMap<>();
        entries.put(null, "ready");
        entries.put("done", null);
        return entries;
    }

    @NullMarked
    public static Map<String, String> presentEntries() {
        return Map.of("done", "ready");
    }

    @NullMarked
    public static Map<String, String> mutableEntries() {
        return new HashMap<>(Map.of("done", "ready"));
    }

    public static Map<String, Integer> integerEntries() {
        return new HashMap<>();
    }

    public static Map<String, List<String>> nestedEntries() {
        return Map.of("labels", List.of("ready"));
    }

    public static List<List<Integer>> nestedIntegers() {
        return List.of(List.of(42));
    }

    public static Map<String, @NonNull List<@Nullable String>> nestedNullableEntries() {
        return Map.of("labels", Collections.singletonList(null));
    }

    public abstract static class NestedProvider implements Provider<Map<String, List<String>>> {}

    public static NestedProvider nestedProvider() {
        return null;
    }

    public static final class Page<T extends @Nullable Object> {
        public @NonNull Iterable<T> getValues() {
            return Collections.emptyList();
        }

        public @Nullable Page<T> getNextPage() {
            return null;
        }

        public T getValue() {
            throw new UnsupportedOperationException();
        }

        public void setValue(T value) {}

        public <T> T unrelatedValue() {
            return null;
        }
    }

    public static @NonNull Page<@NonNull String> textPage() {
        return new Page<>();
    }

    public static @NonNull Page<@Nullable String> nullableTextPage() {
        return new Page<>();
    }

    public static @NonNull Page<Integer> integerPage() {
        return new Page<>();
    }

    public static @NonNull Page<? extends CharSequence> wildcardPage() {
        return new Page<String>();
    }

    @SuppressWarnings("rawtypes")
    public static @NonNull Page rawPage() {
        return new Page();
    }

    public interface Port<T extends @Nullable Object> {
        default T read() {
            throw new UnsupportedOperationException();
        }

        default void write(T value) {}

        default void writeValues(List<T> values) {}

        default @NonNull List<@NonNull Map<@NonNull String, T>> entries() {
            return Collections.emptyList();
        }
    }

    @NullMarked
    public static class PortBase<T extends @Nullable Object> implements Port<T> {}

    public static final class TextPort<T extends @Nullable Object> extends PortBase<T> {}

    public static final class FixedTextPort extends PortBase<@NonNull String> {}

    public static final class NullablePort<T> implements Port<@Nullable T> {}

    public static final class NestedPort<T> implements Port<@NonNull List<@Nullable T>> {}

    @SuppressWarnings("rawtypes")
    public static final class RawPort<T> extends PortBase {}

    public static @NonNull TextPort<@NonNull String> textPort() {
        return new TextPort<>();
    }

    public static @NonNull NullablePort<@NonNull String> nullablePort() {
        return new NullablePort<>();
    }

    public static @NonNull NestedPort<@NonNull String> nestedPort() {
        return new NestedPort<>();
    }

    public static @NonNull RawPort<@NonNull String> rawPort() {
        return new RawPort<>();
    }

    public static final class GenericMap<V> extends HashMap<String, V> {}

    public static @NonNull GenericMap<@NonNull String> genericMap() {
        return new GenericMap<>();
    }

    public static @NonNull GenericMap<String> platformGenericMap() {
        return new GenericMap<>();
    }

    public static final class TaggedList<Tag, V> extends ArrayList<V> {}

    public static @NonNull TaggedList<Integer, @Nullable String> nullableTaggedList() {
        return new TaggedList<>();
    }

    public static @NonNull Map<String, ? extends CharSequence> wildcardEntries() {
        return new HashMap<String, StringBuilder>(Map.of("key", new StringBuilder("value")));
    }

    @NullMarked
    public static List<? extends @Nullable String> nullableWildcardLabels() {
        return new ArrayList<>(Collections.singletonList(null));
    }

    @NullMarked
    public static List<? extends String> nonNullWildcardLabels() {
        return new ArrayList<>(List.of("label"));
    }

    @NullMarked
    public static Map<String, ? extends String> nonNullWildcardEntries() {
        return new HashMap<>(Map.of("key", "value"));
    }

    public static final @NonNull List<? super @NonNull String> TEXT_SINK = new ArrayList<String>();

    public static @NonNull List<? extends @NonNull CharSequence> boundedLabels = new ArrayList<String>();

    @NullMarked
    public static List<? super String> textSink() {
        return new ArrayList<String>();
    }

    @NullMarked
    public static List<? super @Nullable String> nullableTextSink() {
        return new ArrayList<@Nullable String>();
    }

    @NullMarked
    public static List<? super @Nullable CharSequence> nullableSequenceSink() {
        return new ArrayList<@Nullable CharSequence>();
    }

    @NullMarked
    public static ArrayList<? extends String> capturedArrayList() {
        return new ArrayList<String>();
    }

    @NullMarked
    public static Map<? super String, ? super CharSequence> entrySink() {
        return new HashMap<String, CharSequence>();
    }

    @NullMarked
    public static List<? super List<String>> nestedSink() {
        return new ArrayList<List<String>>();
    }

    public static class Box<V extends @Nullable Object> {
        public V value;
        public List<V> history = new ArrayList<>();

        public Box(V value) {
            this.value = value;
        }
    }

    public static final class ChildBox<V extends @Nullable Object> extends Box<V> {
        public ChildBox(V value) {
            super(value);
        }
    }

    public static @NonNull ChildBox<@NonNull String> textBox() {
        return new ChildBox<>("value");
    }

    public static @NonNull Box<@Nullable String> nullableBox() {
        return new Box<>(null);
    }

    public static final @NonNull List<@NonNull String> LABELS = List.of("label");

    public static void requireLabels(List<String> values) {}

    @NullMarked
    public static void requireIntegers(List<Integer> values) {}

    @NullMarked
    public static void requireLongEntries(Map<String, Long> values) {}

    public static void requireNestedLabels(List<List<String>> values) {}

    @NullMarked
    public static void requireSequences(List<? extends CharSequence> values) {}

    @NullMarked
    public static void requireSequenceCollection(Collection<? extends CharSequence> values) {}

    @NullMarked
    public static void requireNullableSequences(List<? extends @Nullable CharSequence> values) {}

    @NullMarked
    public static void requireTextSink(List<? super @Nullable String> values) {}

    @NullMarked
    public static void requireSequenceValues(Map<?, ? extends CharSequence> values) {}

    @NullMarked
    public static void requireNestedSequences(List<? extends List<String>> values) {}

    public static List<List<@Nullable String>> nestedNullableLabels() {
        return List.of(Collections.singletonList(null));
    }

    @NullMarked
    public static List<@Nullable Object> nullableObjects() {
        return new ArrayList<>();
    }

    @NullMarked
    public static void requireNonNullLabels(List<String> values) {}

    @NullMarked
    public static void requireNullableLabels(List<@Nullable String> values) {}

    @NullMarked
    public static void requireNonNullEntries(Map<String, List<String>> values) {}

    public static void requireSettings(Map<String, Object> settings) {}

    public static void requireTextClass(Class<String> type) {}

    public static String fromSupplier(java.util.function.Supplier<String> supplier) {
        return supplier.get();
    }

    public static boolean testLabel(java.util.function.Predicate<String> predicate) {
        return predicate.test("label");
    }

    @NullMarked
    public static boolean testBoundedLabel(java.util.function.Predicate<? super String> predicate) {
        return predicate.test("label");
    }

    @NullMarked
    public static boolean testNullableBoundedLabel(java.util.function.Predicate<? super @Nullable String> predicate) {
        return predicate.test(null);
    }

    @NullMarked
    public static CharSequence fromBoundedSupplier(java.util.function.Supplier<? extends CharSequence> supplier) {
        return supplier.get();
    }

    @NullMarked
    public static <R extends @Nullable Object> R mapLabel(java.util.function.Function<? super String, ? extends R> callback) {
        return callback.apply("label");
    }

    @NullMarked
    public static <R extends @Nullable Object> R mapLabelExact(java.util.function.Function<String, R> callback) {
        return callback.apply("label");
    }

    public static <R extends Number> R readNumber(java.util.function.Supplier<R> callback) {
        return callback.get();
    }

    public static <R> R labelOr(R fallback, java.util.function.Function<String, R> callback) {
        return fallback == null ? callback.apply("label") : fallback;
    }

    public static final class LabelRequest {
        @NullMarked
        public LabelRequest(List<String> labels, java.util.function.Predicate<String> filter) {}
    }

    @NullMarked
    public static class Buffer<T extends @Nullable Object> {
        public T[] values;

        public Buffer(T[] values) {
            this.values = values;
        }

        public T[] read() {
            return values;
        }

        public void replace(T[] replacement) {
            values = replacement;
        }
    }

    public static final class TextBuffer extends Buffer<@NonNull String> {
        public TextBuffer() {
            super(new String[]{"label"});
        }
    }

    public static int required(@NonNull String value) {
        return value.length();
    }

    public int select(@NonNull String value) {
        return value.length();
    }

    public int select(@Nullable CharSequence value) {
        return value == null ? 0 : value.length();
    }

    @NullMarked
    public record Required(String value) {}

    public static class UnmarkedParent {
        public String inherited() {
            return null;
        }
    }

    @NullMarked
    public static final class Marked extends UnmarkedParent {
        public static String text() {
            return "ready";
        }

        @NullUnmarked
        public static String unspecified() {
            return null;
        }

        public static @Nullable String maybe() {
            return null;
        }

        public static <T extends @Nullable Object> T typeVariable() {
            return null;
        }

        public static int size(String value) {
            return value.length();
        }

        public static int optionalSize(@Nullable String value) {
            return value == null ? 0 : value.length();
        }
    }
}
