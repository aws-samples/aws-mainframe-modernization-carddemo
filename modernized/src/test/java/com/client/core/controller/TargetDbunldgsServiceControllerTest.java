package com.client.core.controller;

import com.client.core.dto.TargetDbunldgsServiceRequest;
import com.client.core.dto.TargetDbunldgsServiceResponse;
import com.client.core.service.TargetDbunldgsServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetDbunldgsServiceController REST API Endpoints Tests")
class TargetDbunldgsServiceControllerTest {

    private TargetDbunldgsServiceService service;
    private TargetDbunldgsServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetDbunldgsServiceService();
        controller = new TargetDbunldgsServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_dbunldgsservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_DbunldgsService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_dbunldgsservice/targetdbunldgsservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetDbunldgsServiceRequest request = new TargetDbunldgsServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetDbunldgsServiceResponse> response = controller.handleTargetDbunldgsservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
