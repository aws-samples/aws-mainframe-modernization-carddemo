package com.client.core.controller;

import com.client.core.dto.DatabaseCarddemoAuthfrdsRequest;
import com.client.core.dto.DatabaseCarddemoAuthfrdsResponse;
import com.client.core.service.DatabaseCarddemoAuthfrdsService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseCarddemoAuthfrdsController REST API Endpoints Tests")
class DatabaseCarddemoAuthfrdsControllerTest {

    private DatabaseCarddemoAuthfrdsService service;
    private DatabaseCarddemoAuthfrdsController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseCarddemoAuthfrdsService();
        controller = new DatabaseCarddemoAuthfrdsController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_carddemo_authfrds/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:CARDDEMO.AUTHFRDS", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_carddemo_authfrds/databasecarddemoauthfrds001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseCarddemoAuthfrdsRequest request = new DatabaseCarddemoAuthfrdsRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseCarddemoAuthfrdsResponse> response = controller.handleDatabaseCarddemoAuthfrds001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
