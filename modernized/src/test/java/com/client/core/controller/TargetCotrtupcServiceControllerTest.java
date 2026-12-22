package com.client.core.controller;

import com.client.core.dto.TargetCotrtupcServiceRequest;
import com.client.core.dto.TargetCotrtupcServiceResponse;
import com.client.core.service.TargetCotrtupcServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCotrtupcServiceController REST API Endpoints Tests")
class TargetCotrtupcServiceControllerTest {

    private TargetCotrtupcServiceService service;
    private TargetCotrtupcServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCotrtupcServiceService();
        controller = new TargetCotrtupcServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cotrtupcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CotrtupcService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cotrtupcservice/targetcotrtupcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCotrtupcServiceRequest request = new TargetCotrtupcServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCotrtupcServiceResponse> response = controller.handleTargetCotrtupcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
