package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCotrn01cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrn01cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrn01cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCotrn01cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCotrn01cserviceControllerTest {

    private GeneratedServiceTargetCotrn01cserviceService service;
    private GeneratedServiceTargetCotrn01cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCotrn01cserviceService();
        controller = new GeneratedServiceTargetCotrn01cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cotrn01cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COTRN01CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cotrn01cservice/generatedservicetargetcotrn01cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCotrn01cserviceRequest request = new GeneratedServiceTargetCotrn01cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCotrn01cserviceResponse> response = controller.handleGeneratedServiceTargetCotrn01cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
