package de.ukon.xleplusglue;

import org.junit.jupiter.api.Test;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.*;

class ServicesTest {

    @Test
    void startsBothUnlessToldOtherwise() {
        Services.Plan both = Services.plan(new String[]{"--x=1"}, Map.of());
        assertEquals(Set.of("liger", "gswb"), both.services());
        assertEquals(List.of("--x=1", "--server.port=8080"), both.liger());
        assertTrue(both.gswb().containsAll(List.of("--x=1", "--server.port=8081")));
        assertEquals(Set.of("gswb"),
                Services.plan(new String[]{"--services=gswb"}, Map.of("LIGER_PORT", "9")).services());
    }

    @Test
    void refusesWhatWouldStartTheWrongThing() {
        for (String arg : List.of("--services=", "--services=liger,lm", "--server.port=9000")) {
            assertThrows(IllegalArgumentException.class, () -> Services.plan(new String[]{arg}, Map.of()), arg);
        }
        assertThrows(IllegalArgumentException.class, () -> Services.plan(new String[0], Map.of("LIGER_PORT", "9")));
    }

    /** Both real applications, on the ports set in pom.xml; each has its own endpoints only. */
    @Test
    void bothAnswerInOneProcess() throws Exception {
        Services.main(new String[0]);

        HttpResponse<String> liger = get(18480, "/health");
        assertEquals(200, liger.statusCode());
        assertTrue(liger.body().contains("grammarMessage"), liger.body());
        HttpResponse<String> gswb = get(18481, "/health");
        assertEquals(200, gswb.statusCode());
        assertFalse(gswb.body().contains("grammarMessage"), gswb.body());
        assertEquals(404, get(18481, "/list_configs").statusCode());
    }

    private static HttpResponse<String> get(int port, String path) throws Exception {
        return HttpClient.newHttpClient().send(
                HttpRequest.newBuilder(URI.create("http://localhost:" + port + path)).build(),
                HttpResponse.BodyHandlers.ofString());
    }
}
