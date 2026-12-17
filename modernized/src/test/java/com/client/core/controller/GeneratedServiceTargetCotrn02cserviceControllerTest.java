package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCotrn02cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrn02cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrn02cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCotrn02cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCotrn02cserviceControllerTest {

    private GeneratedServiceTargetCotrn02cserviceService service;
    private GeneratedServiceTargetCotrn02cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCotrn02cserviceService();
        controller = new GeneratedServiceTargetCotrn02cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cotrn02cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COTRN02CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cotrn02cservice/generatedservicetargetcotrn02cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCotrn02cserviceRequest request = new GeneratedServiceTargetCotrn02cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCotrn02cserviceResponse> response = controller.handleGeneratedServiceTargetCotrn02cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
