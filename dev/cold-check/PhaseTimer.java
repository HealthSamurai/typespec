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
        Map.entry("typespec/main$check_cli", "check-cli"),
        Map.entry("typespec/main$run_check", "run-check"),
        Map.entry("typespec/main$source_files", "source-discovery"),
        Map.entry("typespec/main$read_check_inputs", "read+parse"),
        Map.entry("typespec/main$load_project_contracts", "load-contracts"),
        Map.entry("typespec/check$check_files", "check-files"),
        Map.entry("typespec/macro_contracts$prepare_files", "prepare-macros"),
        Map.entry("typespec/macro_contracts$source_schema_declarations", "source-schemas"),
        Map.entry("typespec/macro_contracts$malli_registries", "malli-registries"),
        Map.entry("typespec/env$namespace_vars", "preliminary-vars"),
        Map.entry("typespec/env$var_declarations", "var-declarations-inclusive"),
        Map.entry("typespec/env$build", "environment"),
        Map.entry("typespec/macro_contracts$compile_contracts", "compile-macros"),
        Map.entry("typespec/macro_contracts$infer_source_contracts", "source-macros"),
        Map.entry("typespec/check$compile_normal_guards", "normal-guards"),
        Map.entry("typespec/check$compile_guards", "guards-inclusive"),
        Map.entry("typespec/check$guard_candidate", "guard-candidates"),
        Map.entry("typespec/check$guard_body_valid_QMARK_", "guard-validation-thread-time"),
        Map.entry("typespec/check$private_argument_inputs", "private-inputs"),
        Map.entry("typespec/strict_namespaces$scopes", "strict-scopes"),
        Map.entry("typespec/check$check_multimethod_snapshots_BANG_", "multimethod-snapshots"),
        Map.entry("typespec/check$check_source_file_BANG_", "body-thread-time"),
        Map.entry("typespec/check$preview_source_file", "body-thread-time"),
        Map.entry("typespec/check$preview_source_chunk", "body-thread-time"),
        Map.entry("typespec/check$check_files_parallel_BANG_", "parallel-body-wall"),
        Map.entry("typespec/check$publish_chunk_BANG_", "publish-inclusive"),
        Map.entry("typespec/main$check_report", "report"),
        Map.entry("clojure/data/json$write_str", "serialize"));
    private static final Map<String, String> publishCalls = Map.of(
        "typespec/check$worker_result", "publish-await",
        "typespec/check$replay_return_events", "publish-replay");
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
                    private void startTiming() {
                        mv.visitMethodInsn(Opcodes.INVOKESTATIC, "PhaseTimer", "enter", "()V", false);
                    }

                    private void endTiming(String phase) {
                        mv.visitLdcInsn(phase);
                        mv.visitMethodInsn(Opcodes.INVOKESTATIC, "PhaseTimer", "leave", "(Ljava/lang/String;)V", false);
                    }

                    @Override public void visitCode() {
                        super.visitCode();
                        startTiming();
                    }

                    @Override public void visitMethodInsn(int opcode, String owner, String method,
                                                          String descriptor, boolean isInterface) {
                        // Measure the calls made by the publisher, including recursive replay work once.
                        String phase = name.equals("typespec/check$publish_chunk_BANG_") && method.equals("invokeStatic")
                            ? publishCalls.get(owner) : null;
                        if (phase != null) startTiming();
                        super.visitMethodInsn(opcode, owner, method, descriptor, isInterface);
                        if (phase != null) endTiming(phase);
                    }

                    @Override public void visitInsn(int op) {
                        if (op >= Opcodes.IRETURN && op <= Opcodes.RETURN) endTiming(phases.get(name));
                        super.visitInsn(op);
                    }
                };
            }
        }, 0);
        return writer.toByteArray();
    }
}
