package com.client.core.controller;

import com.client.core.dto.ServiceCardServiceRequest;
import com.client.core.dto.ServiceCardServiceResponse;
import com.client.core.service.ServiceCardServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("ServiceCardServiceController REST API Endpoints Tests")
class ServiceCardServiceControllerTest {

    private ServiceCardServiceService service;
    private ServiceCardServiceController controller;

    @BeforeEach
    void setUp() {
        service = new ServiceCardServiceService();
        controller = new ServiceCardServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/service_card_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("service_card-service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/service_card_service/servicecardservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        ServiceCardServiceRequest request = new ServiceCardServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<ServiceCardServiceResponse> response = controller.handleServiceCardService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
