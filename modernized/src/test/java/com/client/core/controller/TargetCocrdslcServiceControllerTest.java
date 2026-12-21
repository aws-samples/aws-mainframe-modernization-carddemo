package com.client.core.controller;

import com.client.core.dto.TargetCocrdslcServiceRequest;
import com.client.core.dto.TargetCocrdslcServiceResponse;
import com.client.core.service.TargetCocrdslcServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCocrdslcServiceController REST API Endpoints Tests")
class TargetCocrdslcServiceControllerTest {

    private TargetCocrdslcServiceService service;
    private TargetCocrdslcServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCocrdslcServiceService();
        controller = new TargetCocrdslcServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cocrdslcservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CocrdslcService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cocrdslcservice/targetcocrdslcservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCocrdslcServiceRequest request = new TargetCocrdslcServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCocrdslcServiceResponse> response = controller.handleTargetCocrdslcservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
