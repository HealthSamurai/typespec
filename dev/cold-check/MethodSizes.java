import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.nio.file.Path;
import java.util.jar.JarFile;

/** Inspect actual AOT bytecode in a packaged JAR using JDK 25+. */
public final class MethodSizes {
    public static void main(String[] args) throws Exception {
        if (args.length != 1) throw new IllegalArgumentException("Expected a Typespec JAR");
        int subtypeSize = -1;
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
                            if (subtype) subtypeSize = Math.max(size, subtypeSize);
                            if (size >= 8000 || subtype) {
                                System.out.printf("%d %s %s%n", size, name, method.methodName());
                            }
                        }
                    }
                }
            }
        }
        // Cold generated initializers can be large. Guard the hot subtype dispatch specifically.
        if (subtypeSize < 0) throw new IllegalStateException("Missing AOT method sub1?/invokeStatic");
        if (subtypeSize > 8000) throw new IllegalStateException(
                "sub1? exceeds the HotSpot huge method budget: " + subtypeSize + " bytes");
    }
}
