package com.client.core.controller;

import com.client.core.dto.ServiceCustomerServiceRequest;
import com.client.core.dto.ServiceCustomerServiceResponse;
import com.client.core.service.ServiceCustomerServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("ServiceCustomerServiceController REST API Endpoints Tests")
class ServiceCustomerServiceControllerTest {

    private ServiceCustomerServiceService service;
    private ServiceCustomerServiceController controller;

    @BeforeEach
    void setUp() {
        service = new ServiceCustomerServiceService();
        controller = new ServiceCustomerServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/service_customer_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("service_customer-service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/service_customer_service/servicecustomerservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        ServiceCustomerServiceRequest request = new ServiceCustomerServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<ServiceCustomerServiceResponse> response = controller.handleServiceCustomerService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
