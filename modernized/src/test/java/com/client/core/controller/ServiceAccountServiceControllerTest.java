package com.client.core.controller;

import com.client.core.dto.ServiceAccountServiceRequest;
import com.client.core.dto.ServiceAccountServiceResponse;
import com.client.core.service.ServiceAccountServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("ServiceAccountServiceController REST API Endpoints Tests")
class ServiceAccountServiceControllerTest {

    private ServiceAccountServiceService service;
    private ServiceAccountServiceController controller;

    @BeforeEach
    void setUp() {
        service = new ServiceAccountServiceService();
        controller = new ServiceAccountServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/service_account_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("service_account-service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/service_account_service/serviceaccountservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        ServiceAccountServiceRequest request = new ServiceAccountServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<ServiceAccountServiceResponse> response = controller.handleServiceAccountService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
