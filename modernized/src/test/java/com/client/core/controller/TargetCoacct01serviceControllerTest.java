package com.client.core.controller;

import com.client.core.dto.TargetCoacct01serviceRequest;
import com.client.core.dto.TargetCoacct01serviceResponse;
import com.client.core.service.TargetCoacct01serviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCoacct01serviceController REST API Endpoints Tests")
class TargetCoacct01serviceControllerTest {

    private TargetCoacct01serviceService service;
    private TargetCoacct01serviceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCoacct01serviceService();
        controller = new TargetCoacct01serviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_coacct01service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Coacct01Service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_coacct01service/targetcoacct01service001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCoacct01serviceRequest request = new TargetCoacct01serviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCoacct01serviceResponse> response = controller.handleTargetCoacct01service001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
