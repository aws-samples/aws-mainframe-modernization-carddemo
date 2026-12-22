package com.client.core.controller;

import com.client.core.dto.TargetComen01cServiceRequest;
import com.client.core.dto.TargetComen01cServiceResponse;
import com.client.core.service.TargetComen01cServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetComen01cServiceController REST API Endpoints Tests")
class TargetComen01cServiceControllerTest {

    private TargetComen01cServiceService service;
    private TargetComen01cServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetComen01cServiceService();
        controller = new TargetComen01cServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_comen01cservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Comen01cService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_comen01cservice/targetcomen01cservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetComen01cServiceRequest request = new TargetComen01cServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetComen01cServiceResponse> response = controller.handleTargetComen01cservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
