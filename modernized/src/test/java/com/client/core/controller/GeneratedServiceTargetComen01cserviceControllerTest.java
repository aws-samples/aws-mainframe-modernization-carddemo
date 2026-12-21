package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetComen01cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetComen01cserviceResponse;
import com.client.core.service.GeneratedServiceTargetComen01cserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetComen01cserviceController REST API Endpoints Tests")
class GeneratedServiceTargetComen01cserviceControllerTest {

    private GeneratedServiceTargetComen01cserviceService service;
    private GeneratedServiceTargetComen01cserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetComen01cserviceService();
        controller = new GeneratedServiceTargetComen01cserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_comen01cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COMEN01CSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_comen01cservice/generatedservicetargetcomen01cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetComen01cserviceRequest request = new GeneratedServiceTargetComen01cserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetComen01cserviceResponse> response = controller.handleGeneratedServiceTargetComen01cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
