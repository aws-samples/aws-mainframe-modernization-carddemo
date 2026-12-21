package com.client.core.controller;

import com.client.core.dto.TargetCsutldtcServiceRequest;
import com.client.core.dto.TargetCsutldtcServiceResponse;
import com.client.core.service.TargetCsutldtcServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCsutldtcServiceController REST API Endpoints Tests")
class TargetCsutldtcServiceControllerTest {

    private TargetCsutldtcServiceService service;
    private TargetCsutldtcServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCsutldtcServiceService();
        controller = new TargetCsutldtcServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_csutldtcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CsutldtcService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_csutldtcservice/targetcsutldtcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCsutldtcServiceRequest request = new TargetCsutldtcServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCsutldtcServiceResponse> response = controller.handleTargetCsutldtcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
