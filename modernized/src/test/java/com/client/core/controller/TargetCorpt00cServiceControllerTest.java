package com.client.core.controller;

import com.client.core.dto.TargetCorpt00cServiceRequest;
import com.client.core.dto.TargetCorpt00cServiceResponse;
import com.client.core.service.TargetCorpt00cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCorpt00cServiceController REST API Endpoints Tests")
class TargetCorpt00cServiceControllerTest {

    private TargetCorpt00cServiceService service;
    private TargetCorpt00cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCorpt00cServiceService();
        controller = new TargetCorpt00cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_corpt00cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Corpt00cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_corpt00cservice/targetcorpt00cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCorpt00cServiceRequest request = new TargetCorpt00cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCorpt00cServiceResponse> response = controller.handleTargetCorpt00cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
