package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCousr00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCousr00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCousr00cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCousr00cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCousr00cserviceControllerTest {

    private GeneratedServiceTargetCousr00cserviceService service;
    private GeneratedServiceTargetCousr00cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCousr00cserviceService();
        controller = new GeneratedServiceTargetCousr00cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cousr00cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COUSR00CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cousr00cservice/generatedservicetargetcousr00cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCousr00cserviceRequest request = new GeneratedServiceTargetCousr00cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCousr00cserviceResponse> response = controller.handleGeneratedServiceTargetCousr00cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
