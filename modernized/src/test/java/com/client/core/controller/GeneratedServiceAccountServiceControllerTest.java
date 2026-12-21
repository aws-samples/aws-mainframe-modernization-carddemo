package com.client.core.controller;

import com.client.core.dto.GeneratedServiceAccountServiceRequest;
import com.client.core.dto.GeneratedServiceAccountServiceResponse;
import com.client.core.service.GeneratedServiceAccountServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceAccountServiceController REST API Endpoints Tests")
class GeneratedServiceAccountServiceControllerTest {

    private GeneratedServiceAccountServiceService service;
    private GeneratedServiceAccountServiceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceAccountServiceService();
        controller = new GeneratedServiceAccountServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_account_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:ACCOUNT-SERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_account_service/generatedserviceaccountservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceAccountServiceRequest request = new GeneratedServiceAccountServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceAccountServiceResponse> response = controller.handleGeneratedServiceAccountService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
