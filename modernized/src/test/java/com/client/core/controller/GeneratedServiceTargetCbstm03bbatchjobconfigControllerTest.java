package com.client.core.controller;

import com.client.core.dto.GeneratedServiceTargetCbstm03bbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbstm03bbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbstm03bbatchjobconfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceTargetCbstm03bbatchjobconfigController REST API Endpoints Tests")
class GeneratedServiceTargetCbstm03bbatchjobconfigControllerTest {

    private GeneratedServiceTargetCbstm03bbatchjobconfigService service;
    private GeneratedServiceTargetCbstm03bbatchjobconfigController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceTargetCbstm03bbatchjobconfigService();
        controller = new GeneratedServiceTargetCbstm03bbatchjobconfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_target_cbstm03bbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:TARGET_CBSTM03BBATCHJOBCONFIG", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_target_cbstm03bbatchjobconfig/generatedservicetargetcbstm03bbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceTargetCbstm03bbatchjobconfigRequest request = new GeneratedServiceTargetCbstm03bbatchjobconfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceTargetCbstm03bbatchjobconfigResponse> response = controller.handleGeneratedServiceTargetCbstm03bbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
