package de.ukon.xleplusglue;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Starts LiGER and GSWB, each as it is and on its own port, in one process: GSWB still asks LiGER
 * over HTTP. {@code --services=liger} or {@code --services=gswb} starts only that one; the
 * remaining arguments go to each (e.g. {@code --logging.file.name=...}).
 *
 * <p>Environment: {@code LIGER_PORT} (8080), {@code GSWB_PORT} (8081), and whatever the two read
 * themselves. If one cannot start, the process ends with exit code 1.
 */
public final class Services {

    private static final String OPTION = "--services=";
    static final List<String> ALL = List.of("liger", "gswb");

    /** What to start, with the arguments for each. */
    record Plan(Set<String> services, List<String> liger, List<String> gswb) {
    }

    private Services() {
    }

    public static void main(String[] args) {
        Plan plan;
        try {
            plan = plan(args, System.getenv());
        } catch (IllegalArgumentException e) {
            System.err.println(e.getMessage());
            System.exit(2);
            return;
        }
        String starting = "";
        try {
            if (plan.services().contains("liger")) {
                starting = "LiGER";
                de.ukon.liger.webservice.WebApplication.main(plan.liger().toArray(String[]::new));
            }
            if (plan.services().contains("gswb")) {
                starting = "GSWB";
                webservice.WebApplication.main(plan.gswb().toArray(String[]::new));
            }
        } catch (Throwable e) {
            // Spring has logged the cause. Half of it running would look like a started system.
            System.err.println(starting + " could not start: " + e);
            System.exit(1);
        }
    }

    static Plan plan(String[] args, Map<String, String> env) {
        Set<String> services = new LinkedHashSet<>(ALL);
        List<String> common = new ArrayList<>();
        for (String arg : args) {
            if (arg.startsWith(OPTION)) {
                services = new LinkedHashSet<>(Arrays.asList(arg.substring(OPTION.length()).split(",")));
                if (!ALL.containsAll(services)) {
                    throw new IllegalArgumentException(OPTION + " takes " + String.join(",", ALL) + " or one of them");
                }
            } else if (arg.startsWith("--server.port")) {
                throw new IllegalArgumentException("Set the ports with LIGER_PORT and GSWB_PORT, not --server.port");
            } else {
                common.add(arg);
            }
        }
        String ligerPort = env.getOrDefault("LIGER_PORT", "8080");
        if (services.size() == 2 && !ligerPort.equals("8080") && env.get("LIGER_API_URL") == null) {
            throw new IllegalArgumentException("LIGER_PORT is " + ligerPort
                    + ": set LIGER_API_URL too, or GSWB looks for LiGER on port 8080");
        }
        List<String> liger = new ArrayList<>(common);
        liger.add("--server.port=" + ligerPort);
        List<String> gswb = new ArrayList<>(common);
        gswb.add("--server.port=" + env.getOrDefault("GSWB_PORT", "8081"));
        // LiGER's application.properties is on the same classpath and is not meant for GSWB.
        gswb.add("--spring.config.name=gswb");
        return new Plan(services, liger, gswb);
    }
}
