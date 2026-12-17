package com.client.core.controller;

import com.client.core.dto.TargetCousr03cServiceRequest;
import com.client.core.dto.TargetCousr03cServiceResponse;
import com.client.core.service.TargetCousr03cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCousr03cServiceController REST API Endpoints Tests")
class TargetCousr03cServiceControllerTest {

    private TargetCousr03cServiceService service;
    private TargetCousr03cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCousr03cServiceService();
        controller = new TargetCousr03cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cousr03cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cousr03cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cousr03cservice/targetcousr03cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCousr03cServiceRequest request = new TargetCousr03cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCousr03cServiceResponse> response = controller.handleTargetCousr03cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
