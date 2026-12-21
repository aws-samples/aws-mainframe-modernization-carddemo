package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbpaup0cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbpaup0cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbpaup0cbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbpaup0cbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbpaup0cbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbpaup0cbatchjobconfigService service;
    private GeneratedServiceTargetCbpaup0cbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbpaup0cbatchjobconfigService();
        controller = new GeneratedServiceTargetCbpaup0cbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbpaup0cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBPAUP0CBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbpaup0cbatchjobconfig/generatedservicetargetcbpaup0cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbpaup0cbatchjobconfigRequest request = new GeneratedServiceTargetCbpaup0cbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbpaup0cbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbpaup0cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
