package io.swagger.client;

import org.openapitools.jackson.nullable.JsonNullableJackson3Module;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.core.ParameterizedTypeReference;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.HttpRequest;
import org.springframework.http.InvalidMediaTypeException;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.http.client.ClientHttpRequestExecution;
import org.springframework.http.client.ClientHttpRequestInterceptor;
import org.springframework.http.client.ClientHttpResponse;
import org.springframework.http.client.JdkClientHttpRequestFactory;
import org.springframework.http.converter.json.JacksonJsonHttpMessageConverter;
import org.springframework.stereotype.Component;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.util.StringUtils;
import org.springframework.web.client.RestClient;
import org.springframework.web.client.RestClientException;
import org.springframework.web.util.UriComponentsBuilder;
import org.springframework.web.util.UriUtils;
import tools.jackson.databind.DeserializationFeature;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.io.InputStream;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.text.DateFormat;
import java.text.ParseException;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Date;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.TimeZone;

import io.swagger.client.auth.Authentication;
import io.swagger.client.auth.HttpBasicAuth;
import io.swagger.client.auth.ApiKeyAuth;
import io.swagger.client.auth.OAuth;


@Component("io.swagger.client.ApiClient")
public class ApiClient {
    public enum CollectionFormat {
        CSV(","), TSV("\t"), SSV(" "), PIPES("|"), MULTI(null);

        private final String separator;
        private CollectionFormat(String separator) {
            this.separator = separator;
        }

        private String collectionToString(Collection<? extends CharSequence> collection) {
            return StringUtils.collectionToDelimitedString(collection, separator);
        }
    }

    private boolean debugging = false;

    private HttpHeaders defaultHeaders = new HttpHeaders();

    private String basePath = "http://petstore.swagger.io:80/v2";

    private RestClient restClient;

    private Map<String, Authentication> authentications;

    private DateFormat dateFormat;

    public ApiClient() {
        this(RestClient.builder().requestFactory(new JdkClientHttpRequestFactory()));
    }

    /**
     * Create the client from a {@link RestClient.Builder}, such as the one Spring Boot auto-configures.
     * The builder keeps its own settings (request factory, timeouts, interceptors); the Jackson 3 converter
     * with JsonNullable support and response buffering are added on top. The builder is changed in place,
     * so pass a builder that is not shared (Spring Boot's {@code RestClient.Builder} bean is prototype-scoped).
     * @param restClientBuilder builder for the underlying RestClient
     */
    @Autowired
    public ApiClient(RestClient.Builder restClientBuilder) {
        this.restClient = buildRestClient(restClientBuilder);
        init();
    }

    protected void init() {
        // Use RFC3339 format for date and datetime.
        // See http://xml2rfc.ietf.org/public/rfc/html/rfc3339.html#anchor14
        this.dateFormat = new SimpleDateFormat("yyyy-MM-dd'T'HH:mm:ss.SSSXXX");

        // Use UTC as the default time zone.
        this.dateFormat.setTimeZone(TimeZone.getTimeZone("UTC"));

        // Set default User-Agent.
        setUserAgent("Java-SDK");

        // Setup authentications (key: authentication name, value: authentication).
    authentications = new HashMap<String, Authentication>();
    authentications.put("api_key", new ApiKeyAuth("header", "api_key"));
    authentications.put("api_key_query", new ApiKeyAuth("query", "api_key_query"));
    authentications.put("http_basic_test", new HttpBasicAuth());
    authentications.put("petstore_auth", new OAuth());
        // Prevent the authentications from being modified.
        authentications = Collections.unmodifiableMap(authentications);
    }

    /**
     * Get the current base path
     * @return String the base path
     */
    public String getBasePath() {
        return basePath;
    }

    /**
     * Set the base path, which should include the host
     * @param basePath the base path
     * @return ApiClient this client
     */
    public ApiClient setBasePath(String basePath) {
        this.basePath = basePath;
        return this;
    }

    /**
     * Get authentications (key: authentication name, value: authentication).
     * @return Map the currently configured authentication types
     */
    public Map<String, Authentication> getAuthentications() {
        return authentications;
    }

    /**
     * Get authentication for the given name.
     *
     * @param authName The authentication name
     * @return The authentication, null if not found
     */
    public Authentication getAuthentication(String authName) {
        return authentications.get(authName);
    }

    /**
     * Helper method to set username for the first HTTP basic authentication.
     * @param username the username
     */
    public void setUsername(String username) {
        for (Authentication auth : authentications.values()) {
            if (auth instanceof HttpBasicAuth) {
                ((HttpBasicAuth) auth).setUsername(username);
                return;
            }
        }
        throw new RuntimeException("No HTTP basic authentication configured!");
    }

    /**
     * Helper method to set password for the first HTTP basic authentication.
     * @param password the password
     */
    public void setPassword(String password) {
        for (Authentication auth : authentications.values()) {
            if (auth instanceof HttpBasicAuth) {
                ((HttpBasicAuth) auth).setPassword(password);
                return;
            }
        }
        throw new RuntimeException("No HTTP basic authentication configured!");
    }

    /**
     * Helper method to set API key value for the first API key authentication.
     * @param apiKey the API key
     */
    public void setApiKey(String apiKey) {
        for (Authentication auth : authentications.values()) {
            if (auth instanceof ApiKeyAuth) {
                ((ApiKeyAuth) auth).setApiKey(apiKey);
                return;
            }
        }
        throw new RuntimeException("No API key authentication configured!");
    }

    /**
     * Helper method to set API key prefix for the first API key authentication.
     * @param apiKeyPrefix the API key prefix
     */
    public void setApiKeyPrefix(String apiKeyPrefix) {
        for (Authentication auth : authentications.values()) {
            if (auth instanceof ApiKeyAuth) {
                ((ApiKeyAuth) auth).setApiKeyPrefix(apiKeyPrefix);
                return;
            }
        }
        throw new RuntimeException("No API key authentication configured!");
    }

    /**
     * Helper method to set access token for the first OAuth2 authentication.
     * @param accessToken the access token
     */
    public void setAccessToken(String accessToken) {
        for (Authentication auth : authentications.values()) {
            if (auth instanceof OAuth) {
                ((OAuth) auth).setAccessToken(accessToken);
                return;
            }
        }
        throw new RuntimeException("No OAuth2 authentication configured!");
    }

    /**
     * Set the User-Agent header's value (by adding to the default header map).
     * @param userAgent the user agent string
     * @return ApiClient this client
     */
    public ApiClient setUserAgent(String userAgent) {
        addDefaultHeader("User-Agent", userAgent);
        return this;
    }

    /**
     * Add a default header.
     *
     * @param name The header's name
     * @param value The header's value
     * @return ApiClient this client
     */
    public ApiClient addDefaultHeader(String name, String value) {
        defaultHeaders.add(name, value);
        return this;
    }

    /**
     * Enable or disable logging of requests and responses.
     * The underlying {@link RestClient} is rebuilt with (or without) a logging interceptor.
     * Credentials are masked in the log: the Authorization, Proxy-Authorization, Cookie and Set-Cookie headers,
     * and the header or query parameter of every {@link ApiKeyAuth}. Request and response bodies are logged in full,
     * so do not enable debugging where they may contain secrets.
     * @param debugging true to enable debugging
     */
    public void setDebugging(boolean debugging) {
        this.restClient = this.restClient.mutate()
                .requestInterceptors(interceptors -> {
                    interceptors.removeIf(interceptor -> interceptor instanceof ApiClientHttpRequestInterceptor);
                    if (debugging) {
                        interceptors.add(new ApiClientHttpRequestInterceptor());
                    }
                })
                .build();
        this.debugging = debugging;
    }

    /**
     * Check that whether debugging is enabled for this API client.
     * @return boolean true if this client is enabled for debugging, false otherwise
     */
    public boolean isDebugging() {
        return debugging;
    }

    /**
     * Get the date format used to parse/format date parameters.
     * @return DateFormat format
     */
    public DateFormat getDateFormat() {
        return dateFormat;
    }

    /**
     * Set the date format used to parse/format date parameters.
     * @param dateFormat Date format
     * @return API client
     */
    public ApiClient setDateFormat(DateFormat dateFormat) {
        this.dateFormat = dateFormat;
        return this;
    }

    /**
     * Parse the given string into Date object.
     */
    public Date parseDate(String str) {
        try {
            return dateFormat.parse(str);
        } catch (ParseException e) {
            throw new RuntimeException(e);
        }
    }

    /**
     * Format the given Date object into string.
     */
    public String formatDate(Date date) {
        return dateFormat.format(date);
    }

    /**
     * Format the given parameter object into string.
     * @param param the object to convert
     * @return String the parameter represented as a String
     */
    public String parameterToString(Object param) {
        if (param == null) {
            return "";
        } else if (param instanceof Date) {
            return formatDate( (Date) param);
        } else if (param instanceof Collection) {
            StringBuilder b = new StringBuilder();
            for(Object o : (Collection<?>) param) {
                if(b.length() > 0) {
                    b.append(",");
                }
                b.append(String.valueOf(o));
            }
            return b.toString();
        } else {
            return String.valueOf(param);
        }
    }

    /**
     * Converts a parameter to a {@link MultiValueMap} for use in REST requests
     * @param collectionFormat The format to convert to
     * @param name The name of the parameter
     * @param value The parameter's value
     * @return a Map containing the String value(s) of the input parameter
     */
    public MultiValueMap<String, String> parameterToMultiValueMap(CollectionFormat collectionFormat, String name, Object value) {
        final MultiValueMap<String, String> params = new LinkedMultiValueMap<String, String>();

        if (name == null || name.isEmpty() || value == null) {
            return params;
        }

        if(collectionFormat == null) {
            collectionFormat = CollectionFormat.CSV;
        }

        Collection<?> valueCollection = null;
        if (value instanceof Collection) {
            valueCollection = (Collection<?>) value;
        } else {
            params.add(name, parameterToString(value));
            return params;
        }

        if (valueCollection.isEmpty()){
            return params;
        }

        if (collectionFormat.equals(CollectionFormat.MULTI)) {
            for (Object item : valueCollection) {
                params.add(name, parameterToString(item));
            }
            return params;
        }

        List<String> values = new ArrayList<String>();
        for(Object o : valueCollection) {
            values.add(parameterToString(o));
        }
        params.add(name, collectionFormat.collectionToString(values));

        return params;
    }

    /**
    * Check if the given {@code String} is a JSON MIME.
    * @param mediaType the input MediaType
    * @return boolean true if the MediaType represents JSON, false otherwise
    */
    public boolean isJsonMime(String mediaType) {
        // "* / *" is default to JSON
        if ("*/*".equals(mediaType)) {
            return true;
        }

        try {
            return isJsonMime(MediaType.parseMediaType(mediaType));
        } catch (InvalidMediaTypeException e) {
        }
        return false;
    }

    /**
     * Check if the given MIME is a JSON MIME.
     * JSON MIME examples:
     *     application/json
     *     application/json; charset=UTF8
     *     APPLICATION/JSON
     * @param mediaType the input MediaType
     * @return boolean true if the MediaType represents JSON, false otherwise
     */
    public boolean isJsonMime(MediaType mediaType) {
        return mediaType != null && (MediaType.APPLICATION_JSON.isCompatibleWith(mediaType) || mediaType.getSubtype().matches("^.*\\+json[;]?\\s*$"));
    }

    /**
     * Select the Accept header's value from the given accepts array:
     *     if JSON exists in the given array, use it;
     *     otherwise use all of them (joining into a string)
     *
     * @param accepts The accepts array to select from
     * @return List The list of MediaTypes to use for the Accept header
     */
    public List<MediaType> selectHeaderAccept(String[] accepts) {
        if (accepts.length == 0) {
            return null;
        }
        for (String accept : accepts) {
            MediaType mediaType = MediaType.parseMediaType(accept);
            if (isJsonMime(mediaType)) {
                return Collections.singletonList(mediaType);
            }
        }
        return MediaType.parseMediaTypes(StringUtils.arrayToCommaDelimitedString(accepts));
    }

    /**
     * Select the Content-Type header's value from the given array:
     *     if JSON exists in the given array, use it;
     *     otherwise use the first one of the array.
     *
     * @param contentTypes The Content-Type array to select from
     * @return MediaType The Content-Type header to use. If the given array is empty, or has only
     *         wildcard types such as {@code *}{@code /*} (not allowed as a Content-Type), JSON will be used.
     */
    public MediaType selectHeaderContentType(String[] contentTypes) {
        MediaType firstConcrete = null;
        for (String contentType : contentTypes) {
            MediaType mediaType = MediaType.parseMediaType(contentType);
            if (mediaType.isWildcardType() || mediaType.isWildcardSubtype()) {
                continue;
            }
            if (isJsonMime(mediaType)) {
                return mediaType;
            }
            if (firstConcrete == null) {
                firstConcrete = mediaType;
            }
        }
        return firstConcrete != null ? firstConcrete : MediaType.APPLICATION_JSON;
    }

    /**
     * Select the body to use for the request
     * @param obj the body object
     * @param formParams the form parameters
     * @param contentType the content type of the request
     * @return Object the selected body
     */
    protected Object selectBody(Object obj, MultiValueMap<String, Object> formParams, MediaType contentType) {
        boolean isForm = MediaType.MULTIPART_FORM_DATA.isCompatibleWith(contentType) || MediaType.APPLICATION_FORM_URLENCODED.isCompatibleWith(contentType);
        return isForm ? formParams : obj;
    }

    /**
     * Invoke API by sending HTTP request with the given options.
     * 4xx and 5xx responses are raised by the {@link RestClient} as
     * {@link org.springframework.web.client.HttpClientErrorException} and
     * {@link org.springframework.web.client.HttpServerErrorException}.
     *
     * @param <T> the return type to use
     * @param path The sub-path of the HTTP URL
     * @param method The request method
     * @param queryParams The query parameters
     * @param body The request body object
     * @param headerParams The header parameters
     * @param formParams The form parameters
     * @param accept The request's Accept header
     * @param contentType The request's Content-Type header
     * @param authNames The authentications to apply
     * @param returnType The return type into which to deserialize the response
     * @return ResponseEntity&lt;T&gt; The response of the chosen type
     */
    public <T> ResponseEntity<T> invokeAPI(String path, HttpMethod method, MultiValueMap<String, String> queryParams, Object body, HttpHeaders headerParams, MultiValueMap<String, Object> formParams, List<MediaType> accept, MediaType contentType, String[] authNames, ParameterizedTypeReference<T> returnType) throws RestClientException {
        updateParamsForAuth(authNames, queryParams, headerParams);

        final RestClient.RequestBodySpec requestSpec = restClient.method(method).uri(buildUri(path, queryParams));
        if (accept != null) {
            requestSpec.accept(accept.toArray(new MediaType[0]));
        }
        if (contentType != null) {
            requestSpec.contentType(contentType);
        }
        requestSpec.headers(headers -> {
            addHeaders(headerParams, headers);
            addHeaders(defaultHeaders, headers);
        });

        final Object requestBody = selectBody(body, formParams, contentType);
        if (requestBody != null) {
            requestSpec.body(requestBody);
        }

        final ResponseEntity<T> responseEntity = requestSpec.retrieve().toEntity(returnType);

        if (responseEntity.getStatusCode().is2xxSuccessful()) {
            return responseEntity;
        } else {
            // The default status handler of the RestClient raises 4xx and 5xx responses.
            throw new RestClientException("API returned " + responseEntity.getStatusCode() + " and it wasn't handled by the RestClient status handler");
        }
    }

    /**
     * Copy non-null header values onto the request headers
     * @param source The headers to copy
     * @param target The headers of the request being built
     */
    protected void addHeaders(HttpHeaders source, HttpHeaders target) {
        for (Entry<String, List<String>> entry : source.headerSet()) {
            for (String value : entry.getValue()) {
                if (value != null) {
                    target.add(entry.getKey(), value);
                }
            }
        }
    }

    /**
     * Build the RestClient used to make HTTP requests, with Jackson 3 and JsonNullable support.
     * @param builder builder to configure
     * @return RestClient
     */
    protected RestClient buildRestClient(RestClient.Builder builder) {
        final JsonMapper jsonMapper = JsonMapper.builder()
                .addModule(new JsonNullableJackson3Module())
                .disable(DeserializationFeature.FAIL_ON_UNKNOWN_PROPERTIES)
                .build();

        return builder
                .configureMessageConverters(converters -> converters
                        .registerDefaults()
                        .withJsonConverter(new JacksonJsonHttpMessageConverter(jsonMapper)))
                // This allows us to read the response more than once - Necessary for debugging.
                .bufferContent((uri, method) -> true)
                .build();
    }

    /**
     * Builds the request URI. The path arrives already encoded (the API classes encode path variables);
     * query names and values are encoded strictly here, so characters such as '&amp;', '=' and '+' in a value
     * cannot change the meaning of the query string. {@link UriComponentsBuilder#encode()} would leave '+' alone,
     * which servers decode as a space.
     */
    private URI buildUri(String path, MultiValueMap<String, String> queryParams) {
        final UriComponentsBuilder builder = UriComponentsBuilder.fromUriString(basePath).path(path);
        if (queryParams != null && !queryParams.isEmpty()) {
            final List<String> pairs = new ArrayList<String>();
            for (Entry<String, List<String>> entry : queryParams.entrySet()) {
                final String name = UriUtils.encode(entry.getKey(), StandardCharsets.UTF_8);
                for (String value : entry.getValue()) {
                    pairs.add(value == null ? name : name + "=" + UriUtils.encode(value, StandardCharsets.UTF_8));
                }
            }
            builder.query(String.join("&", pairs));
        }
        return builder.build(true).toUri();
    }

    /**
     * Update query and header parameters based on authentication settings.
     *
     * @param authNames The authentications to apply
     * @param queryParams The query parameters
     * @param headerParams The header parameters
     */
    private void updateParamsForAuth(String[] authNames, MultiValueMap<String, String> queryParams, HttpHeaders headerParams) {
        for (String authName : authNames) {
            Authentication auth = authentications.get(authName);
            if (auth == null) {
                throw new RestClientException("Authentication undefined: " + authName);
            }
            auth.applyToParams(queryParams, headerParams);
        }
    }

    private static final String MASKED_VALUE = "MASKED";
    private static final Set<String> SENSITIVE_HEADERS = Set.of("authorization", "proxy-authorization", "cookie", "set-cookie");

    /** Names of the headers (location "header") or query parameters (location "query") that carry an API key. */
    private Set<String> apiKeyNames(String location) {
        final Set<String> names = new HashSet<String>();
        for (Authentication auth : authentications.values()) {
            if (auth instanceof ApiKeyAuth && location.equals(((ApiKeyAuth) auth).getLocation())) {
                names.add(((ApiKeyAuth) auth).getParamName().toLowerCase(Locale.ROOT));
            }
        }
        return names;
    }

    private Map<String, List<String>> maskHeaders(HttpHeaders headers) {
        final Set<String> apiKeyHeaders = apiKeyNames("header");
        final Map<String, List<String>> masked = new LinkedHashMap<String, List<String>>();
        for (String name : headers.headerNames()) {
            final String lowerName = name.toLowerCase(Locale.ROOT);
            if (SENSITIVE_HEADERS.contains(lowerName) || apiKeyHeaders.contains(lowerName)) {
                masked.put(name, Collections.singletonList(MASKED_VALUE));
            } else {
                masked.put(name, headers.get(name));
            }
        }
        return masked;
    }

    private String maskUri(URI uri) {
        final String rawQuery = uri.getRawQuery();
        final Set<String> apiKeyParams = apiKeyNames("query");
        if (rawQuery == null || apiKeyParams.isEmpty()) {
            return uri.toString();
        }
        final List<String> pairs = new ArrayList<String>();
        for (String pair : rawQuery.split("&")) {
            final int separator = pair.indexOf('=');
            final String name = separator < 0 ? pair : pair.substring(0, separator);
            final boolean sensitive = apiKeyParams.contains(UriUtils.decode(name, StandardCharsets.UTF_8).toLowerCase(Locale.ROOT));
            pairs.add(sensitive && separator >= 0 ? name + "=" + MASKED_VALUE : pair);
        }
        final String uriString = uri.toString();
        return uriString.substring(0, uriString.indexOf('?')) + "?" + String.join("&", pairs);
    }

    private class ApiClientHttpRequestInterceptor implements ClientHttpRequestInterceptor {
        private final Logger log = LoggerFactory.getLogger(ApiClientHttpRequestInterceptor.class);

        @Override
        public ClientHttpResponse intercept(HttpRequest request, byte[] body, ClientHttpRequestExecution execution) throws IOException {
            logRequest(request, body);
            ClientHttpResponse response = execution.execute(request, body);
            logResponse(response);
            return response;
        }

        private void logRequest(HttpRequest request, byte[] body) {
            log.info("URI: {}", maskUri(request.getURI()));
            log.info("HTTP Method: {}", request.getMethod());
            log.info("HTTP Headers: {}", maskHeaders(request.getHeaders()));
            log.info("Request Body: {}", new String(body, StandardCharsets.UTF_8));
        }

        private void logResponse(ClientHttpResponse response) throws IOException {
            log.info("HTTP Status Code: {}", response.getStatusCode().value());
            log.info("Status Text: {}", response.getStatusText());
            log.info("HTTP Headers: {}", maskHeaders(response.getHeaders()));
            log.info("Response Body: {}", bodyToString(response.getBody()));
        }

        private String bodyToString(InputStream body) throws IOException {
            return new String(body.readAllBytes(), StandardCharsets.UTF_8);
        }
    }
}
