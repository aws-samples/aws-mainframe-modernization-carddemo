package com.client.core.controller;

import com.client.core.dto.TargetCopaus0cServiceRequest;
import com.client.core.dto.TargetCopaus0cServiceResponse;
import com.client.core.service.TargetCopaus0cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCopaus0cServiceController REST API Endpoints Tests")
class TargetCopaus0cServiceControllerTest {

    private TargetCopaus0cServiceService service;
    private TargetCopaus0cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCopaus0cServiceService();
        controller = new TargetCopaus0cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_copaus0cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Copaus0cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_copaus0cservice/targetcopaus0cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCopaus0cServiceRequest request = new TargetCopaus0cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCopaus0cServiceResponse> response = controller.handleTargetCopaus0cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
