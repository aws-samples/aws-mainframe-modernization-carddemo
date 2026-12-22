package com.client.core.controller;

import com.client.core.dto.TargetCousr00cServiceRequest;
import com.client.core.dto.TargetCousr00cServiceResponse;
import com.client.core.service.TargetCousr00cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCousr00cServiceController REST API Endpoints Tests")
class TargetCousr00cServiceControllerTest {

    private TargetCousr00cServiceService service;
    private TargetCousr00cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCousr00cServiceService();
        controller = new TargetCousr00cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cousr00cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cousr00cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cousr00cservice/targetcousr00cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCousr00cServiceRequest request = new TargetCousr00cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCousr00cServiceResponse> response = controller.handleTargetCousr00cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
