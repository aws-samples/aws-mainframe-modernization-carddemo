package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbact03cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbact03cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbact03cbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbact03cbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbact03cbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbact03cbatchjobconfigService service;
    private GeneratedServiceTargetCbact03cbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbact03cbatchjobconfigService();
        controller = new GeneratedServiceTargetCbact03cbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbact03cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBACT03CBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbact03cbatchjobconfig/generatedservicetargetcbact03cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbact03cbatchjobconfigRequest request = new GeneratedServiceTargetCbact03cbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbact03cbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbact03cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
