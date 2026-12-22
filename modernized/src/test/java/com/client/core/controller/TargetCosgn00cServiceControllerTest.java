package com.client.core.controller;

import com.client.core.dto.TargetCosgn00cServiceRequest;
import com.client.core.dto.TargetCosgn00cServiceResponse;
import com.client.core.service.TargetCosgn00cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCosgn00cServiceController REST API Endpoints Tests")
class TargetCosgn00cServiceControllerTest {

    private TargetCosgn00cServiceService service;
    private TargetCosgn00cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCosgn00cServiceService();
        controller = new TargetCosgn00cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cosgn00cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cosgn00cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cosgn00cservice/targetcosgn00cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCosgn00cServiceRequest request = new TargetCosgn00cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCosgn00cServiceResponse> response = controller.handleTargetCosgn00cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
