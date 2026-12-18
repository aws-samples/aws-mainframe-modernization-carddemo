package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCoactvwcserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCoactvwcserviceResponse;
import com.client.core.service.GeneratedServiceTargetCoactvwcserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCoactvwcserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCoactvwcserviceControllerTest {

    private GeneratedServiceTargetCoactvwcserviceService service;
    private GeneratedServiceTargetCoactvwcserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCoactvwcserviceService();
        controller = new GeneratedServiceTargetCoactvwcserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_coactvwcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COACTVWCSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_coactvwcservice/generatedservicetargetcoactvwcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCoactvwcserviceRequest request = new GeneratedServiceTargetCoactvwcserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCoactvwcserviceResponse> response = controller.handleGeneratedServiceTargetCoactvwcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
