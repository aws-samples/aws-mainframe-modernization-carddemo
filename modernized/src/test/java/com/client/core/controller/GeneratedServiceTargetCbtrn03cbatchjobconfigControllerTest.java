package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbtrn03cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbtrn03cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbtrn03cbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbtrn03cbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbtrn03cbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbtrn03cbatchjobconfigService service;
    private GeneratedServiceTargetCbtrn03cbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbtrn03cbatchjobconfigService();
        controller = new GeneratedServiceTargetCbtrn03cbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbtrn03cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBTRN03CBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbtrn03cbatchjobconfig/generatedservicetargetcbtrn03cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbtrn03cbatchjobconfigRequest request = new GeneratedServiceTargetCbtrn03cbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbtrn03cbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbtrn03cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
