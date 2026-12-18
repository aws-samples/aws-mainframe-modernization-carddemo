package com.client.core.controller;

import com.client.core.dto.ServiceTransactionServiceRequest;
import com.client.core.dto.ServiceTransactionServiceResponse;
import com.client.core.service.ServiceTransactionServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("ServiceTransactionServiceController REST API Endpoints Tests")
class ServiceTransactionServiceControllerTest {

    private ServiceTransactionServiceService service;
    private ServiceTransactionServiceController controller;

    @BeforeEach
    void setUp() {
        service = new ServiceTransactionServiceService();
        controller = new ServiceTransactionServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/service_transaction_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("service_transaction-service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/service_transaction_service/servicetransactionservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        ServiceTransactionServiceRequest request = new ServiceTransactionServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<ServiceTransactionServiceResponse> response = controller.handleServiceTransactionService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
