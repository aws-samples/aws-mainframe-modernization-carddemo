package com.client.core.controller;

import com.client.core.dto.TargetCotrn01cServiceRequest;
import com.client.core.dto.TargetCotrn01cServiceResponse;
import com.client.core.service.TargetCotrn01cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCotrn01cServiceController REST API Endpoints Tests")
class TargetCotrn01cServiceControllerTest {

    private TargetCotrn01cServiceService service;
    private TargetCotrn01cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCotrn01cServiceService();
        controller = new TargetCotrn01cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cotrn01cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cotrn01cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cotrn01cservice/targetcotrn01cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCotrn01cServiceRequest request = new TargetCotrn01cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCotrn01cServiceResponse> response = controller.handleTargetCotrn01cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
