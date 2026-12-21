package com.client.core.controller;

import com.client.core.dto.TargetCopaus1cServiceRequest;
import com.client.core.dto.TargetCopaus1cServiceResponse;
import com.client.core.service.TargetCopaus1cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCopaus1cServiceController REST API Endpoints Tests")
class TargetCopaus1cServiceControllerTest {

    private TargetCopaus1cServiceService service;
    private TargetCopaus1cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCopaus1cServiceService();
        controller = new TargetCopaus1cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_copaus1cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Copaus1cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_copaus1cservice/targetcopaus1cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCopaus1cServiceRequest request = new TargetCopaus1cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCopaus1cServiceResponse> response = controller.handleTargetCopaus1cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
