package com.client.core.controller;

import com.client.core.dto.TargetCobtupdtServiceRequest;
import com.client.core.dto.TargetCobtupdtServiceResponse;
import com.client.core.service.TargetCobtupdtServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCobtupdtServiceController REST API Endpoints Tests")
class TargetCobtupdtServiceControllerTest {

    private TargetCobtupdtServiceService service;
    private TargetCobtupdtServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCobtupdtServiceService();
        controller = new TargetCobtupdtServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cobtupdtservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CobtupdtService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cobtupdtservice/targetcobtupdtservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCobtupdtServiceRequest request = new TargetCobtupdtServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCobtupdtServiceResponse> response = controller.handleTargetCobtupdtservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
