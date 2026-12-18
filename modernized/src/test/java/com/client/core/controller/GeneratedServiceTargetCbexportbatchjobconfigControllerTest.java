package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbexportbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbexportbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbexportbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbexportbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbexportbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbexportbatchjobconfigService service;
    private GeneratedServiceTargetCbexportbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbexportbatchjobconfigService();
        controller = new GeneratedServiceTargetCbexportbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbexportbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBEXPORTBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbexportbatchjobconfig/generatedservicetargetcbexportbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbexportbatchjobconfigRequest request = new GeneratedServiceTargetCbexportbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbexportbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbexportbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
