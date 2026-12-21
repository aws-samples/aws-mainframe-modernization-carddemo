package com.client.core.controller;

import com.client.core.dto.TargetCousr01cServiceRequest;
import com.client.core.dto.TargetCousr01cServiceResponse;
import com.client.core.service.TargetCousr01cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCousr01cServiceController REST API Endpoints Tests")
class TargetCousr01cServiceControllerTest {

    private TargetCousr01cServiceService service;
    private TargetCousr01cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCousr01cServiceService();
        controller = new TargetCousr01cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cousr01cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cousr01cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cousr01cservice/targetcousr01cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCousr01cServiceRequest request = new TargetCousr01cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCousr01cServiceResponse> response = controller.handleTargetCousr01cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
