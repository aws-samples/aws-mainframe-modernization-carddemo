package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetPaudblodserviceRequest;
import com.client.core.dto.GeneratedServiceTargetPaudblodserviceResponse;
import com.client.core.service.GeneratedServiceTargetPaudblodserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetPaudblodserviceController REST API Endpoints Tests")
class GeneratedServiceTargetPaudblodserviceControllerTest {

    private GeneratedServiceTargetPaudblodserviceService service;
    private GeneratedServiceTargetPaudblodserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetPaudblodserviceService();
        controller = new GeneratedServiceTargetPaudblodserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_paudblodservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_PAUDBLODSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_paudblodservice/generatedservicetargetpaudblodservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetPaudblodserviceRequest request = new GeneratedServiceTargetPaudblodserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetPaudblodserviceResponse> response = controller.handleGeneratedServiceTargetPaudblodservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
