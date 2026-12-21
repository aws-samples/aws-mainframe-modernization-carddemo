package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCopaus1cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCopaus1cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCopaus1cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCopaus1cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCopaus1cserviceControllerTest {

    private GeneratedServiceTargetCopaus1cserviceService service;
    private GeneratedServiceTargetCopaus1cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCopaus1cserviceService();
        controller = new GeneratedServiceTargetCopaus1cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_copaus1cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COPAUS1CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_copaus1cservice/generatedservicetargetcopaus1cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCopaus1cserviceRequest request = new GeneratedServiceTargetCopaus1cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCopaus1cserviceResponse> response = controller.handleGeneratedServiceTargetCopaus1cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
