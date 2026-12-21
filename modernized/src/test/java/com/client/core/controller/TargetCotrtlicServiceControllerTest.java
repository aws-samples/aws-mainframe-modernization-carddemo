package com.client.core.controller;

import com.client.core.dto.TargetCotrtlicServiceRequest;
import com.client.core.dto.TargetCotrtlicServiceResponse;
import com.client.core.service.TargetCotrtlicServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCotrtlicServiceController REST API Endpoints Tests")
class TargetCotrtlicServiceControllerTest {

    private TargetCotrtlicServiceService service;
    private TargetCotrtlicServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCotrtlicServiceService();
        controller = new TargetCotrtlicServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cotrtlicservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CotrtlicService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cotrtlicservice/targetcotrtlicservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCotrtlicServiceRequest request = new TargetCotrtlicServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCotrtlicServiceResponse> response = controller.handleTargetCotrtlicservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
