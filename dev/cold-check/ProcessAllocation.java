import java.lang.management.ManagementFactory;
import com.sun.management.ThreadMXBean;

public final class ProcessAllocation {
    public static void premain(String args) {
        var threads = ManagementFactory.getPlatformMXBean(ThreadMXBean.class);
        if (threads == null || !threads.isThreadAllocatedMemorySupported()) {
            throw new IllegalStateException("Thread allocation accounting is unavailable");
        }
        if (!threads.isThreadAllocatedMemoryEnabled()) {
            threads.setThreadAllocatedMemoryEnabled(true);
        }
        Runtime.getRuntime().addShutdownHook(new Thread(() -> {
            var bytes = threads.getTotalThreadAllocatedBytes();
            if (bytes < 0) {
                throw new IllegalStateException("Process allocation accounting is unavailable");
            }
            System.err.println("Estimated JVM heap allocations (bytes): " + bytes);
        }, "typespec-allocation-counter"));
    }
}
