package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCousr03cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCousr03cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCousr03cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCousr03cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCousr03cserviceControllerTest {

    private GeneratedServiceTargetCousr03cserviceService service;
    private GeneratedServiceTargetCousr03cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCousr03cserviceService();
        controller = new GeneratedServiceTargetCousr03cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cousr03cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COUSR03CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cousr03cservice/generatedservicetargetcousr03cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCousr03cserviceRequest request = new GeneratedServiceTargetCousr03cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCousr03cserviceResponse> response = controller.handleGeneratedServiceTargetCousr03cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
