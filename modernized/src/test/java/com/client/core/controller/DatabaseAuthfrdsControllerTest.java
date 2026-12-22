package com.client.core.controller;

import com.client.core.dto.DatabaseAuthfrdsRequest;
import com.client.core.dto.DatabaseAuthfrdsResponse;
import com.client.core.service.DatabaseAuthfrdsService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseAuthfrdsController REST API Endpoints Tests")
class DatabaseAuthfrdsControllerTest {

    private DatabaseAuthfrdsService service;
    private DatabaseAuthfrdsController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseAuthfrdsService();
        controller = new DatabaseAuthfrdsController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_authfrds/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:AUTHFRDS", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_authfrds/databaseauthfrds001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseAuthfrdsRequest request = new DatabaseAuthfrdsRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseAuthfrdsResponse> response = controller.handleDatabaseAuthfrds001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
