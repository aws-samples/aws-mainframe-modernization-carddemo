package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTransactionServiceRequest;
import com.client.core.dto.GeneratedServiceTransactionServiceResponse;
import com.client.core.service.GeneratedServiceTransactionServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTransactionServiceController REST API Endpoints Tests")
class GeneratedServiceTransactionServiceControllerTest {

    private GeneratedServiceTransactionServiceService service;
    private GeneratedServiceTransactionServiceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTransactionServiceService();
        controller = new GeneratedServiceTransactionServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_transaction_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TRANSACTION-SERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_transaction_service/generatedservicetransactionservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTransactionServiceRequest request = new GeneratedServiceTransactionServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTransactionServiceResponse> response = controller.handleGeneratedServiceTransactionService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
