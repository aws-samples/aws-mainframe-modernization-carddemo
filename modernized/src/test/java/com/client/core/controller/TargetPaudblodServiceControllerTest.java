package com.client.core.controller;

import com.client.core.dto.TargetPaudblodServiceRequest;
import com.client.core.dto.TargetPaudblodServiceResponse;
import com.client.core.service.TargetPaudblodServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetPaudblodServiceController REST API Endpoints Tests")
class TargetPaudblodServiceControllerTest {

    private TargetPaudblodServiceService service;
    private TargetPaudblodServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetPaudblodServiceService();
        controller = new TargetPaudblodServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_paudblodservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_PaudblodService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_paudblodservice/targetpaudblodservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetPaudblodServiceRequest request = new TargetPaudblodServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetPaudblodServiceResponse> response = controller.handleTargetPaudblodservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
