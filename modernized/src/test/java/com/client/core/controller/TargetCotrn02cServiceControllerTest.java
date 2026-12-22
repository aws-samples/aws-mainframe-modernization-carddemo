package com.client.core.controller;

import com.client.core.dto.TargetCotrn02cServiceRequest;
import com.client.core.dto.TargetCotrn02cServiceResponse;
import com.client.core.service.TargetCotrn02cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCotrn02cServiceController REST API Endpoints Tests")
class TargetCotrn02cServiceControllerTest {

    private TargetCotrn02cServiceService service;
    private TargetCotrn02cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCotrn02cServiceService();
        controller = new TargetCotrn02cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cotrn02cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cotrn02cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cotrn02cservice/targetcotrn02cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCotrn02cServiceRequest request = new TargetCotrn02cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCotrn02cServiceResponse> response = controller.handleTargetCotrn02cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
