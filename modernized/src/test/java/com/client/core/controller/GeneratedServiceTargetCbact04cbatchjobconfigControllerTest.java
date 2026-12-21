package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbact04cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbact04cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbact04cbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbact04cbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbact04cbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbact04cbatchjobconfigService service;
    private GeneratedServiceTargetCbact04cbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbact04cbatchjobconfigService();
        controller = new GeneratedServiceTargetCbact04cbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbact04cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBACT04CBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbact04cbatchjobconfig/generatedservicetargetcbact04cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbact04cbatchjobconfigRequest request = new GeneratedServiceTargetCbact04cbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbact04cbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbact04cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
