package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbact01cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbact01cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbact01cbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbact01cbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbact01cbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbact01cbatchjobconfigService service;
    private GeneratedServiceTargetCbact01cbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbact01cbatchjobconfigService();
        controller = new GeneratedServiceTargetCbact01cbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbact01cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBACT01CBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbact01cbatchjobconfig/generatedservicetargetcbact01cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbact01cbatchjobconfigRequest request = new GeneratedServiceTargetCbact01cbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbact01cbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbact01cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
