package typespec.fixture;

import java.util.ArrayList;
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
    public static @Nullable String nullableText;
    public static @NonNull String presentText = "ready";
    public @Nullable String nullableLabel;

    static {
        if (Boolean.parseBoolean("true")) {
            throw new AssertionError("Static analysis must not initialize this class");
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

        default @NonNull List<@NonNull Map<@NonNull String, T>> entries() {
            return Collections.emptyList();
        }
    }

    @NullMarked
    public static class PortBase<T extends @Nullable Object> implements Port<T> {}

    public static final class TextPort<T extends @Nullable Object> extends PortBase<T> {}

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
