import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.nio.file.Path;
import java.util.Set;
import java.util.jar.JarFile;

/** Inspect actual AOT bytecode in a packaged JAR using JDK 25+. */
public final class MethodSizes {
    // Existing exceptions only. Remove entries as the dispatchers are split.
    private static final Set<String> OVERSIZED = Set.of(
            "typespec/check$apply_transducer.class",
            "typespec/check$check_files_with_class_resolutions.class",
            "typespec/check$narrow_test.class",
            "typespec/check$run_deferred_call.class",
            "typespec/main$check_project_STAR_.class",
            "typespec/syntax$def_fixed_map.class",
            "typespec/types$parse_type.class");

    public static void main(String[] args) throws Exception {
        if (args.length != 1) throw new IllegalArgumentException("Expected a Typespec JAR");
        boolean foundSubtype = false;
        int violations = 0;
        var parser = ClassFile.of();
        try (var jar = new JarFile(Path.of(args[0]).toFile())) {
            for (var entry : java.util.Collections.list(jar.entries())) {
                String name = entry.getName();
                if (!name.startsWith("typespec/") || !name.endsWith(".class")) continue;
                try (var in = jar.getInputStream(entry)) {
                    var cls = parser.parse(in.readAllBytes());
                    for (var method : cls.methods()) {
                        if (method.code().orElse(null) instanceof CodeAttribute code) {
                            int size = code.codeLength();
                            boolean subtype = name.equals("typespec/types$sub1_QMARK_.class")
                                    && method.methodName().equalsString("invokeStatic");
                            if (subtype) foundSubtype = true;
                            if (size > 8000 && method.methodName().equalsString("invokeStatic")
                                    && !OVERSIZED.contains(name)) violations++;
                            if (size >= 8000 || subtype) {
                                System.out.printf("%d %s %s%n", size, name, method.methodName());
                            }
                        }
                    }
                }
            }
        }
        if (!foundSubtype) throw new IllegalStateException("Missing AOT method sub1?/invokeStatic");
        if (violations > 0) throw new IllegalStateException(
                violations + " new invokeStatic methods exceed the HotSpot budget of 8000 bytes");
    }
}
