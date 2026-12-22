package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbimportbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbimportbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbimportbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbimportbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbimportbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbimportbatchjobconfigService service;
    private GeneratedServiceTargetCbimportbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbimportbatchjobconfigService();
        controller = new GeneratedServiceTargetCbimportbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbimportbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBIMPORTBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbimportbatchjobconfig/generatedservicetargetcbimportbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbimportbatchjobconfigRequest request = new GeneratedServiceTargetCbimportbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbimportbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbimportbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
