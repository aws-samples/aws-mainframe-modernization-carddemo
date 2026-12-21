package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCorpt00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCorpt00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCorpt00cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCorpt00cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCorpt00cserviceControllerTest {

    private GeneratedServiceTargetCorpt00cserviceService service;
    private GeneratedServiceTargetCorpt00cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCorpt00cserviceService();
        controller = new GeneratedServiceTargetCorpt00cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_corpt00cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CORPT00CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_corpt00cservice/generatedservicetargetcorpt00cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCorpt00cserviceRequest request = new GeneratedServiceTargetCorpt00cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCorpt00cserviceResponse> response = controller.handleGeneratedServiceTargetCorpt00cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
