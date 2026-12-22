package com.client.core.controller;

import com.client.core.dto.TargetCopaus2cServiceRequest;
import com.client.core.dto.TargetCopaus2cServiceResponse;
import com.client.core.service.TargetCopaus2cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCopaus2cServiceController REST API Endpoints Tests")
class TargetCopaus2cServiceControllerTest {

    private TargetCopaus2cServiceService service;
    private TargetCopaus2cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCopaus2cServiceService();
        controller = new TargetCopaus2cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_copaus2cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Copaus2cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_copaus2cservice/targetcopaus2cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCopaus2cServiceRequest request = new TargetCopaus2cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCopaus2cServiceResponse> response = controller.handleTargetCopaus2cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
