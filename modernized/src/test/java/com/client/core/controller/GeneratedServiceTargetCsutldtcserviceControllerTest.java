package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCsutldtcserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCsutldtcserviceResponse;
import com.client.core.service.GeneratedServiceTargetCsutldtcserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCsutldtcserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCsutldtcserviceControllerTest {

    private GeneratedServiceTargetCsutldtcserviceService service;
    private GeneratedServiceTargetCsutldtcserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCsutldtcserviceService();
        controller = new GeneratedServiceTargetCsutldtcserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_csutldtcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CSUTLDTCSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_csutldtcservice/generatedservicetargetcsutldtcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCsutldtcserviceRequest request = new GeneratedServiceTargetCsutldtcserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCsutldtcserviceResponse> response = controller.handleGeneratedServiceTargetCsutldtcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
