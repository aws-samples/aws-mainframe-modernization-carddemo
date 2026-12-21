package com.client.core.controller;

import com.client.core.dto.TargetCopaua0cServiceRequest;
import com.client.core.dto.TargetCopaua0cServiceResponse;
import com.client.core.service.TargetCopaua0cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCopaua0cServiceController REST API Endpoints Tests")
class TargetCopaua0cServiceControllerTest {

    private TargetCopaua0cServiceService service;
    private TargetCopaua0cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCopaua0cServiceService();
        controller = new TargetCopaua0cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_copaua0cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Copaua0cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_copaua0cservice/targetcopaua0cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCopaua0cServiceRequest request = new TargetCopaua0cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCopaua0cServiceResponse> response = controller.handleTargetCopaua0cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
