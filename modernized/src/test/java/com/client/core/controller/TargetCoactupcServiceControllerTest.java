package com.client.core.controller;

import com.client.core.dto.TargetCoactupcServiceRequest;
import com.client.core.dto.TargetCoactupcServiceResponse;
import com.client.core.service.TargetCoactupcServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCoactupcServiceController REST API Endpoints Tests")
class TargetCoactupcServiceControllerTest {

    private TargetCoactupcServiceService service;
    private TargetCoactupcServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCoactupcServiceService();
        controller = new TargetCoactupcServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_coactupcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CoactupcService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_coactupcservice/targetcoactupcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCoactupcServiceRequest request = new TargetCoactupcServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCoactupcServiceResponse> response = controller.handleTargetCoactupcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
