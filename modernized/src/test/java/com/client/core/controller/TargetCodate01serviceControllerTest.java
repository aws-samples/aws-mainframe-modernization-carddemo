package com.client.core.controller;

import com.client.core.dto.TargetCodate01serviceRequest;
import com.client.core.dto.TargetCodate01serviceResponse;
import com.client.core.service.TargetCodate01serviceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCodate01serviceController REST API Endpoints Tests")
class TargetCodate01serviceControllerTest {

    private TargetCodate01serviceService service;
    private TargetCodate01serviceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCodate01serviceService();
        controller = new TargetCodate01serviceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_codate01service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Codate01Service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_codate01service/targetcodate01service001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCodate01serviceRequest request = new TargetCodate01serviceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCodate01serviceResponse> response = controller.handleTargetCodate01service001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
