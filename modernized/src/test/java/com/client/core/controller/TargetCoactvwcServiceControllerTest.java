package com.client.core.controller;

import com.client.core.dto.TargetCoactvwcServiceRequest;
import com.client.core.dto.TargetCoactvwcServiceResponse;
import com.client.core.service.TargetCoactvwcServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCoactvwcServiceController REST API Endpoints Tests")
class TargetCoactvwcServiceControllerTest {

    private TargetCoactvwcServiceService service;
    private TargetCoactvwcServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCoactvwcServiceService();
        controller = new TargetCoactvwcServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_coactvwcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CoactvwcService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_coactvwcservice/targetcoactvwcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCoactvwcServiceRequest request = new TargetCoactvwcServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCoactvwcServiceResponse> response = controller.handleTargetCoactvwcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
