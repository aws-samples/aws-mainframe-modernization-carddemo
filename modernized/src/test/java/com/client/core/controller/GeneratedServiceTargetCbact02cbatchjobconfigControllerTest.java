package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbact02cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbact02cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbact02cbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbact02cbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbact02cbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbact02cbatchjobconfigService service;
    private GeneratedServiceTargetCbact02cbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbact02cbatchjobconfigService();
        controller = new GeneratedServiceTargetCbact02cbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbact02cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBACT02CBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbact02cbatchjobconfig/generatedservicetargetcbact02cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbact02cbatchjobconfigRequest request = new GeneratedServiceTargetCbact02cbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbact02cbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbact02cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
