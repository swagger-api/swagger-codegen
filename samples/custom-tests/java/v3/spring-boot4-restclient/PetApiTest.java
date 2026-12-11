package io.swagger.client.api;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.sun.net.httpserver.HttpServer;
import io.swagger.client.ApiClient;
import io.swagger.client.model.Pet;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openapitools.jackson.nullable.JsonNullable;
import org.springframework.web.client.HttpClientErrorException;
import org.springframework.web.client.HttpServerErrorException;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Runs the generated Spring Boot 4 (RestClient, Jackson 3) client against a local JDK HTTP server.
 * No extra test dependencies are needed.
 */
public class PetApiTest {

    private HttpServer server;
    private PetApi api;
    private final AtomicReference<String> lastBody = new AtomicReference<>();
    private final AtomicReference<String> lastRequestLine = new AtomicReference<>();
    private volatile int status = 200;
    private volatile String responseBody = "";

    @BeforeEach
    void setUp() throws IOException {
        server = HttpServer.create(new InetSocketAddress("localhost", 0), 0);
        server.createContext("/", exchange -> {
            lastRequestLine.set(exchange.getRequestMethod() + " " + exchange.getRequestURI());
            lastBody.set(new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
            byte[] bytes = responseBody.getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(status, bytes.length == 0 ? -1 : bytes.length);
            if (bytes.length > 0) {
                exchange.getResponseBody().write(bytes);
            }
            exchange.close();
        });
        server.start();
        api = new PetApi(new ApiClient().setBasePath("http://localhost:" + server.getAddress().getPort()));
    }

    @AfterEach
    void tearDown() {
        server.stop(0);
    }

    @Test
    void getPetByIdDeserializesResponse() {
        responseBody = "{\"id\":7,\"name\":\"doggie\",\"photoUrls\":[],\"unknownField\":1}";
        Pet pet = api.getPetById(7L);
        assertEquals("GET /pet/7", lastRequestLine.get());
        assertEquals(7L, pet.getId());
        assertEquals("doggie", pet.getName());
    }

    @Test
    void addPetSerializesBody() {
        api.addPet(new Pet().id(1L).name("rex"));
        assertTrue(lastRequestLine.get().startsWith("POST /pet"));
        assertTrue(lastBody.get().contains("\"name\":\"rex\""), lastBody.get());
    }

    @Test
    void clientErrorIsMappedToHttpClientErrorException() {
        status = 404;
        responseBody = "{\"message\":\"not found\"}";
        HttpClientErrorException e = assertThrows(HttpClientErrorException.class, () -> api.getPetById(1L));
        assertEquals(404, e.getStatusCode().value());
        assertTrue(e.getResponseBodyAsString().contains("not found"));
    }

    @Test
    void serverErrorIsMappedToHttpServerErrorException() {
        status = 503;
        HttpServerErrorException e = assertThrows(HttpServerErrorException.class, () -> api.getPetById(1L));
        assertEquals(503, e.getStatusCode().value());
    }

    @Test
    void missingRequiredParameterFailsBeforeCall() {
        assertThrows(HttpClientErrorException.class, () -> api.getPetById(null));
        assertNull(lastRequestLine.get());
    }

    public static class NullableBody extends Pet {
        @JsonInclude(JsonInclude.Include.NON_ABSENT)
        public JsonNullable<String> explicitNull = JsonNullable.of(null);
        @JsonInclude(JsonInclude.Include.NON_ABSENT)
        public JsonNullable<String> value = JsonNullable.of("x");
        @JsonInclude(JsonInclude.Include.NON_ABSENT)
        public JsonNullable<String> undefined = JsonNullable.undefined();
    }

    @Test
    void jsonNullableIsSerializedWithJackson3Module() {
        api.addPet(new NullableBody());
        String body = lastBody.get();
        assertTrue(body.contains("\"explicitNull\":null"), body);
        assertTrue(body.contains("\"value\":\"x\""), body);
        assertFalse(body.contains("undefined"), body);
    }
}
