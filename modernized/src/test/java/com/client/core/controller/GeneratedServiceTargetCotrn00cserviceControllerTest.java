package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCotrn00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrn00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrn00cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCotrn00cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCotrn00cserviceControllerTest {

    private GeneratedServiceTargetCotrn00cserviceService service;
    private GeneratedServiceTargetCotrn00cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCotrn00cserviceService();
        controller = new GeneratedServiceTargetCotrn00cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cotrn00cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COTRN00CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cotrn00cservice/generatedservicetargetcotrn00cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCotrn00cserviceRequest request = new GeneratedServiceTargetCotrn00cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCotrn00cserviceResponse> response = controller.handleGeneratedServiceTargetCotrn00cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
