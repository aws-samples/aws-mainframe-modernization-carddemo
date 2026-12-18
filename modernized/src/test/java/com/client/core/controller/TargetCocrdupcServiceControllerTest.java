package com.client.core.controller;

import com.client.core.dto.TargetCocrdupcServiceRequest;
import com.client.core.dto.TargetCocrdupcServiceResponse;
import com.client.core.service.TargetCocrdupcServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCocrdupcServiceController REST API Endpoints Tests")
class TargetCocrdupcServiceControllerTest {

    private TargetCocrdupcServiceService service;
    private TargetCocrdupcServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCocrdupcServiceService();
        controller = new TargetCocrdupcServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cocrdupcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CocrdupcService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cocrdupcservice/targetcocrdupcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCocrdupcServiceRequest request = new TargetCocrdupcServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCocrdupcServiceResponse> response = controller.handleTargetCocrdupcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
