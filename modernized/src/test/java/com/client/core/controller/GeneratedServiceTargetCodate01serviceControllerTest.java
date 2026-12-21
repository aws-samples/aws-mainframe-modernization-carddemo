package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCodate01serviceRequest;
import com.client.core.dto.GeneratedServiceTargetCodate01serviceResponse;
import com.client.core.service.GeneratedServiceTargetCodate01serviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCodate01serviceController REST API Endpoints Tests")
class GeneratedServiceTargetCodate01serviceControllerTest {

    private GeneratedServiceTargetCodate01serviceService service;
    private GeneratedServiceTargetCodate01serviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCodate01serviceService();
        controller = new GeneratedServiceTargetCodate01serviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_codate01service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CODATE01SERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_codate01service/generatedservicetargetcodate01service001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCodate01serviceRequest request = new GeneratedServiceTargetCodate01serviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCodate01serviceResponse> response = controller.handleGeneratedServiceTargetCodate01service001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
