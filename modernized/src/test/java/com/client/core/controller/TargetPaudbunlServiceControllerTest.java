package com.client.core.controller;

import com.client.core.dto.TargetPaudbunlServiceRequest;
import com.client.core.dto.TargetPaudbunlServiceResponse;
import com.client.core.service.TargetPaudbunlServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetPaudbunlServiceController REST API Endpoints Tests")
class TargetPaudbunlServiceControllerTest {

    private TargetPaudbunlServiceService service;
    private TargetPaudbunlServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetPaudbunlServiceService();
        controller = new TargetPaudbunlServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_paudbunlservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_PaudbunlService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_paudbunlservice/targetpaudbunlservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetPaudbunlServiceRequest request = new TargetPaudbunlServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetPaudbunlServiceResponse> response = controller.handleTargetPaudbunlservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
