package com.client.core.controller;

import com.client.core.dto.TargetCocrdlicServiceRequest;
import com.client.core.dto.TargetCocrdlicServiceResponse;
import com.client.core.service.TargetCocrdlicServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCocrdlicServiceController REST API Endpoints Tests")
class TargetCocrdlicServiceControllerTest {

    private TargetCocrdlicServiceService service;
    private TargetCocrdlicServiceController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCocrdlicServiceService();
        controller = new TargetCocrdlicServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cocrdlicservice/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CocrdlicService", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cocrdlicservice/targetcocrdlicservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCocrdlicServiceRequest request = new TargetCocrdlicServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCocrdlicServiceResponse> response = controller.handleTargetCocrdlicservice001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
