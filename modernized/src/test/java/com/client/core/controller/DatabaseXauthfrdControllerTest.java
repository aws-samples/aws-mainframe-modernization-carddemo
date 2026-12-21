package com.client.core.controller;

import com.client.core.dto.DatabaseXauthfrdRequest;
import com.client.core.dto.DatabaseXauthfrdResponse;
import com.client.core.service.DatabaseXauthfrdService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseXauthfrdController REST API Endpoints Tests")
class DatabaseXauthfrdControllerTest {

    private DatabaseXauthfrdService service;
    private DatabaseXauthfrdController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseXauthfrdService();
        controller = new DatabaseXauthfrdController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_xauthfrd/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:XAUTHFRD", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_xauthfrd/databasexauthfrd001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseXauthfrdRequest request = new DatabaseXauthfrdRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseXauthfrdResponse> response = controller.handleDatabaseXauthfrd001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
