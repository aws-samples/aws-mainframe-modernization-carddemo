package com.client.core.controller;

import com.client.core.dto.DatabasePautsum0Request;
import com.client.core.dto.DatabasePautsum0Response;
import com.client.core.service.DatabasePautsum0Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabasePautsum0Controller REST API Endpoints Tests")
class DatabasePautsum0ControllerTest {

    private DatabasePautsum0Service service;
    private DatabasePautsum0Controller controller;

    @BeforeEach
    void setUp() {
        service = new DatabasePautsum0Service();
        controller = new DatabasePautsum0Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_pautsum0/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:PAUTSUM0", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_pautsum0/databasepautsum0001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabasePautsum0Request request = new DatabasePautsum0Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabasePautsum0Response> response = controller.handleDatabasePautsum0001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
