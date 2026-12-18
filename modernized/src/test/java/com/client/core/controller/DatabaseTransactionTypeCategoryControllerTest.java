package com.client.core.controller;

import com.client.core.dto.DatabaseTransactionTypeCategoryRequest;
import com.client.core.dto.DatabaseTransactionTypeCategoryResponse;
import com.client.core.service.DatabaseTransactionTypeCategoryService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseTransactionTypeCategoryController REST API Endpoints Tests")
class DatabaseTransactionTypeCategoryControllerTest {

    private DatabaseTransactionTypeCategoryService service;
    private DatabaseTransactionTypeCategoryController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseTransactionTypeCategoryService();
        controller = new DatabaseTransactionTypeCategoryController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_transaction_type_category/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:TRANSACTION_TYPE_CATEGORY", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_transaction_type_category/databasetransactiontypecategory001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseTransactionTypeCategoryRequest request = new DatabaseTransactionTypeCategoryRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseTransactionTypeCategoryResponse> response = controller.handleDatabaseTransactionTypeCategory001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
