package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCosgn00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCosgn00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCosgn00cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCosgn00cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCosgn00cserviceControllerTest {

    private GeneratedServiceTargetCosgn00cserviceService service;
    private GeneratedServiceTargetCosgn00cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCosgn00cserviceService();
        controller = new GeneratedServiceTargetCosgn00cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cosgn00cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COSGN00CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cosgn00cservice/generatedservicetargetcosgn00cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCosgn00cserviceRequest request = new GeneratedServiceTargetCosgn00cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCosgn00cserviceResponse> response = controller.handleGeneratedServiceTargetCosgn00cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
