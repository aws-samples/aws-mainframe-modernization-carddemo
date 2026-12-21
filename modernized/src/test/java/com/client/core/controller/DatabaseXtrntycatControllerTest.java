package com.client.core.controller;

import com.client.core.dto.DatabaseXtrntycatRequest;
import com.client.core.dto.DatabaseXtrntycatResponse;
import com.client.core.service.DatabaseXtrntycatService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseXtrntycatController REST API Endpoints Tests")
class DatabaseXtrntycatControllerTest {

    private DatabaseXtrntycatService service;
    private DatabaseXtrntycatController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseXtrntycatService();
        controller = new DatabaseXtrntycatController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_xtrntycat/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:XTRNTYCAT", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_xtrntycat/databasextrntycat001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseXtrntycatRequest request = new DatabaseXtrntycatRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseXtrntycatResponse> response = controller.handleDatabaseXtrntycat001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
