package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCoacct01serviceRequest;
import com.client.core.dto.GeneratedServiceTargetCoacct01serviceResponse;
import com.client.core.service.GeneratedServiceTargetCoacct01serviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCoacct01serviceController REST API Endpoints Tests")
class GeneratedServiceTargetCoacct01serviceControllerTest {

    private GeneratedServiceTargetCoacct01serviceService service;
    private GeneratedServiceTargetCoacct01serviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCoacct01serviceService();
        controller = new GeneratedServiceTargetCoacct01serviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_coacct01service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COACCT01SERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_coacct01service/generatedservicetargetcoacct01service001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCoacct01serviceRequest request = new GeneratedServiceTargetCoacct01serviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCoacct01serviceResponse> response = controller.handleGeneratedServiceTargetCoacct01service001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
