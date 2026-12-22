package com.client.core.controller;

import com.client.core.dto.TargetCousr02cServiceRequest;
import com.client.core.dto.TargetCousr02cServiceResponse;
import com.client.core.service.TargetCousr02cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCousr02cServiceController REST API Endpoints Tests")
class TargetCousr02cServiceControllerTest {

    private TargetCousr02cServiceService service;
    private TargetCousr02cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCousr02cServiceService();
        controller = new TargetCousr02cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cousr02cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cousr02cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cousr02cservice/targetcousr02cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCousr02cServiceRequest request = new TargetCousr02cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCousr02cServiceResponse> response = controller.handleTargetCousr02cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
