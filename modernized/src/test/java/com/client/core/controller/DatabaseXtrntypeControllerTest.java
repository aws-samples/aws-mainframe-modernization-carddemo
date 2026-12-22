package com.client.core.controller;

import com.client.core.dto.DatabaseXtrntypeRequest;
import com.client.core.dto.DatabaseXtrntypeResponse;
import com.client.core.service.DatabaseXtrntypeService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseXtrntypeController REST API Endpoints Tests")
class DatabaseXtrntypeControllerTest {

    private DatabaseXtrntypeService service;
    private DatabaseXtrntypeController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseXtrntypeService();
        controller = new DatabaseXtrntypeController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_xtrntype/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:XTRNTYPE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_xtrntype/databasextrntype001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseXtrntypeRequest request = new DatabaseXtrntypeRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseXtrntypeResponse> response = controller.handleDatabaseXtrntype001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
