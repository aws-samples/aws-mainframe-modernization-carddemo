package com.client.core.controller;

import com.client.core.dto.DatabasePautindxRequest;
import com.client.core.dto.DatabasePautindxResponse;
import com.client.core.service.DatabasePautindxService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabasePautindxController REST API Endpoints Tests")
class DatabasePautindxControllerTest {

    private DatabasePautindxService service;
    private DatabasePautindxController controller;

    @BeforeEach
    void setUp() {
        service = new DatabasePautindxService();
        controller = new DatabasePautindxController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_pautindx/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:PAUTINDX", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_pautindx/databasepautindx001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabasePautindxRequest request = new DatabasePautindxRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabasePautindxResponse> response = controller.handleDatabasePautindx001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
