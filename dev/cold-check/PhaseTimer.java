// Separate from the timed ABBA runs. Instruments AOT entry points, including
// direct-linked calls that bypass Clojure Vars.
import java.lang.instrument.ClassFileTransformer;
import java.lang.instrument.Instrumentation;
import java.security.ProtectionDomain;
import java.util.ArrayDeque;
import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.LongAdder;
import org.objectweb.asm.*;

public final class PhaseTimer implements ClassFileTransformer {
    private static final Map<String, String> phases = Map.ofEntries(
        Map.entry("typespec/main$read_check_inputs", "read+parse"),
        Map.entry("typespec/env$build", "environment"),
        Map.entry("typespec/check$compile_normal_guards", "normal-guards"),
        Map.entry("typespec/check$compile_guards", "guards-inclusive"),
        Map.entry("typespec/check$guard_candidate", "guard-candidates"),
        Map.entry("typespec/check$guard_body_valid_QMARK_", "guard-validation-thread-time"),
        Map.entry("typespec/check$private_argument_inputs", "private-inputs"),
        Map.entry("typespec/check$check_source_file_BANG_", "body-thread-time"),
        Map.entry("typespec/check$preview_source_file", "body-thread-time"),
        Map.entry("typespec/check$preview_source_chunk", "body-thread-time"),
        Map.entry("typespec/check$check_files_parallel_BANG_", "parallel-body-wall"),
        Map.entry("typespec/main$check_report", "report"),
        Map.entry("clojure/data/json$write_str", "serialize"));
    private static final ThreadLocal<ArrayDeque<Long>> starts = ThreadLocal.withInitial(ArrayDeque::new);
    private static final Map<String, LongAdder> totals = new ConcurrentHashMap<>();

    public static void premain(String options, Instrumentation instrument) {
        instrument.addTransformer(new PhaseTimer());
        Runtime.getRuntime().addShutdownHook(new Thread(() ->
            new TreeMap<>(totals).forEach((phase, ns) ->
                System.err.printf("%s %.3f ms%n", phase, ns.sum() / 1e6))));
    }

    public static void enter() { starts.get().push(System.nanoTime()); }

    public static void leave(String phase) {
        long elapsed = System.nanoTime() - starts.get().pop();
        totals.computeIfAbsent(phase, k -> new LongAdder()).add(elapsed);
    }

    @Override public byte[] transform(ClassLoader loader, String name, Class<?> redef,
                                      ProtectionDomain domain, byte[] bytes) {
        if (name == null || !phases.containsKey(name)) return null;
        ClassReader reader = new ClassReader(bytes);
        ClassWriter writer = new ClassWriter(reader, ClassWriter.COMPUTE_MAXS);
        reader.accept(new ClassVisitor(Opcodes.ASM9, writer) {
            @Override public MethodVisitor visitMethod(int access, String method, String desc,
                                                       String sig, String[] exceptions) {
                MethodVisitor mv = super.visitMethod(access, method, desc, sig, exceptions);
                if (!method.equals("invokeStatic")) return mv;
                return new MethodVisitor(Opcodes.ASM9, mv) {
                    @Override public void visitCode() {
                        super.visitCode();
                        mv.visitMethodInsn(Opcodes.INVOKESTATIC, "PhaseTimer", "enter", "()V", false);
                    }
                    @Override public void visitInsn(int op) {
                        if (op >= Opcodes.IRETURN && op <= Opcodes.RETURN) {
                            mv.visitLdcInsn(phases.get(name));
                            mv.visitMethodInsn(Opcodes.INVOKESTATIC, "PhaseTimer", "leave", "(Ljava/lang/String;)V", false);
                        }
                        super.visitInsn(op);
                    }
                };
            }
        }, 0);
        return writer.toByteArray();
    }
}
