package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetDbunldgsserviceRequest;
import com.client.core.dto.GeneratedServiceTargetDbunldgsserviceResponse;
import com.client.core.service.GeneratedServiceTargetDbunldgsserviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetDbunldgsserviceController REST API Endpoints Tests")
class GeneratedServiceTargetDbunldgsserviceControllerTest {

    private GeneratedServiceTargetDbunldgsserviceService service;
    private GeneratedServiceTargetDbunldgsserviceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetDbunldgsserviceService();
        controller = new GeneratedServiceTargetDbunldgsserviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_dbunldgsservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_DBUNLDGSSERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_dbunldgsservice/generatedservicetargetdbunldgsservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetDbunldgsserviceRequest request = new GeneratedServiceTargetDbunldgsserviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetDbunldgsserviceResponse> response = controller.handleGeneratedServiceTargetDbunldgsservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
