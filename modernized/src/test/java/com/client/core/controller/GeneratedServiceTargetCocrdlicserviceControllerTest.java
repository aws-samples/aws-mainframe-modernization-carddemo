package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCocrdlicserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCocrdlicserviceResponse;
import com.client.core.service.GeneratedServiceTargetCocrdlicserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCocrdlicserviceController REST API Endpoints Tests")
class GeneratedServiceTargetCocrdlicserviceControllerTest {

    private GeneratedServiceTargetCocrdlicserviceService service;
    private GeneratedServiceTargetCocrdlicserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCocrdlicserviceService();
        controller = new GeneratedServiceTargetCocrdlicserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cocrdlicservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_COCRDLICSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cocrdlicservice/generatedservicetargetcocrdlicservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCocrdlicserviceRequest request = new GeneratedServiceTargetCocrdlicserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCocrdlicserviceResponse> response = controller.handleGeneratedServiceTargetCocrdlicservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
