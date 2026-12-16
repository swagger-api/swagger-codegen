package io.swagger.client.api;

import com.fasterxml.jackson.annotation.JsonInclude;
import com.sun.net.httpserver.HttpServer;
import io.swagger.client.ApiClient;
import io.swagger.client.model.Pet;
import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.openapitools.jackson.nullable.JsonNullable;
import org.slf4j.LoggerFactory;
import org.springframework.web.client.HttpClientErrorException;
import org.springframework.web.client.HttpServerErrorException;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Runs the generated Spring Boot 4 (RestClient, Jackson 3) client against a local JDK HTTP server.
 * No extra test dependencies are needed.
 */
public class PetApiTest {

    private HttpServer server;
    private ApiClient apiClient;
    private PetApi api;
    private UserApi userApi;
    private final AtomicReference<String> lastBody = new AtomicReference<>();
    private final AtomicReference<String> lastRequestLine = new AtomicReference<>();
    private volatile int status = 200;
    private volatile String responseBody = "";
    private volatile String setCookie = "session=SECRET-COOKIE";

    @BeforeEach
    void setUp() throws IOException {
        server = HttpServer.create(new InetSocketAddress("localhost", 0), 0);
        server.createContext("/", exchange -> {
            lastRequestLine.set(exchange.getRequestMethod() + " " + exchange.getRequestURI());
            lastBody.set(new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
            byte[] bytes = responseBody.getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.getResponseHeaders().add("Set-Cookie", setCookie);
            exchange.sendResponseHeaders(status, bytes.length == 0 ? -1 : bytes.length);
            if (bytes.length > 0) {
                exchange.getResponseBody().write(bytes);
            }
            exchange.close();
        });
        server.start();
        apiClient = new ApiClient().setBasePath("http://localhost:" + server.getAddress().getPort());
        api = new PetApi(apiClient);
        userApi = new UserApi(apiClient);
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
        HttpClientErrorException e = assertThrows(HttpClientErrorException.class, () -> api.getPetById(null));
        assertEquals(400, e.getStatusCode().value());
        assertTrue(e.getMessage().contains("Missing the required parameter 'petId'"), e.getMessage());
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

    @Test
    void queryValuesAreEncodedStrictly() {
        responseBody = "\"ok\"";
        userApi.loginUser("a&b=c+d", "x y");
        assertEquals("GET /user/login?username=a%26b%3Dc%2Bd&password=x%20y", lastRequestLine.get());
    }

    @Test
    void pathVariablesAreEncodedStrictly() {
        responseBody = "{}";
        userApi.getUserByName("a b/c+d%");
        assertEquals("GET /user/a%20b%2Fc%2Bd%25", lastRequestLine.get());
    }

    @Test
    void debugLogMasksCredentials() {
        Logger logger = (Logger) LoggerFactory.getLogger(ApiClient.class.getName() + "$ApiClientHttpRequestInterceptor");
        Level previousLevel = logger.getLevel();
        logger.setLevel(Level.DEBUG);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        logger.addAppender(appender);
        try {
            apiClient.setDebugging(true);
            apiClient.setApiKey("SECRET-API-KEY");
            apiClient.addDefaultHeader("Authorization", "Bearer SECRET-TOKEN");
            responseBody = "{\"id\":1,\"name\":\"rex\",\"photoUrls\":[]}";
            api.getPetById(1L);
        } finally {
            logger.detachAppender(appender);
            appender.stop();
            logger.setLevel(previousLevel);
        }
        String log = appender.list.stream().map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
        assertFalse(log.contains("SECRET-API-KEY"), log);
        assertFalse(log.contains("SECRET-TOKEN"), log);
        assertFalse(log.contains("SECRET-COOKIE"), log);
        assertTrue(log.contains("MASKED"), log);
        assertTrue(log.contains("URI: http://localhost:"), log);
        assertTrue(log.contains("Accept"), log);
    }
}
