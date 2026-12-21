package com.client.core.controller;

import com.client.core.dto.TargetCobswaitServiceRequest;
import com.client.core.dto.TargetCobswaitServiceResponse;
import com.client.core.service.TargetCobswaitServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCobswaitServiceController REST API Endpoints Tests")
class TargetCobswaitServiceControllerTest {

    private TargetCobswaitServiceService service;
    private TargetCobswaitServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCobswaitServiceService();
        controller = new TargetCobswaitServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cobswaitservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CobswaitService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cobswaitservice/targetcobswaitservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCobswaitServiceRequest request = new TargetCobswaitServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCobswaitServiceResponse> response = controller.handleTargetCobswaitservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
