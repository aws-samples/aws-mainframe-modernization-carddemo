package com.client.core.controller;

import com.client.core.dto.DatabaseTransactionTypeRequest;
import com.client.core.dto.DatabaseTransactionTypeResponse;
import com.client.core.service.DatabaseTransactionTypeService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseTransactionTypeController REST API Endpoints Tests")
class DatabaseTransactionTypeControllerTest {

    private DatabaseTransactionTypeService service;
    private DatabaseTransactionTypeController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseTransactionTypeService();
        controller = new DatabaseTransactionTypeController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_transaction_type/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:TRANSACTION_TYPE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_transaction_type/databasetransactiontype001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseTransactionTypeRequest request = new DatabaseTransactionTypeRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseTransactionTypeResponse> response = controller.handleDatabaseTransactionType001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
