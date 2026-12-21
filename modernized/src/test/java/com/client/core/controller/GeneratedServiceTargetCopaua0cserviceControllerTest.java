package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCopaua0cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCopaua0cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCopaua0cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCopaua0cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCopaua0cserviceControllerTest {

    private GeneratedServiceTargetCopaua0cserviceService service;
    private GeneratedServiceTargetCopaua0cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCopaua0cserviceService();
        controller = new GeneratedServiceTargetCopaua0cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_copaua0cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COPAUA0CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_copaua0cservice/generatedservicetargetcopaua0cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCopaua0cserviceRequest request = new GeneratedServiceTargetCopaua0cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCopaua0cserviceResponse> response = controller.handleGeneratedServiceTargetCopaua0cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
