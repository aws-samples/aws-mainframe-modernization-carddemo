package com.client.core.controller;

import com.client.core.dto.ServiceBatchOrchestrationServiceRequest;
import com.client.core.dto.ServiceBatchOrchestrationServiceResponse;
import com.client.core.service.ServiceBatchOrchestrationServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("ServiceBatchOrchestrationServiceController REST API Endpoints Tests")
class ServiceBatchOrchestrationServiceControllerTest {

    private ServiceBatchOrchestrationServiceService service;
    private ServiceBatchOrchestrationServiceController controller;

    @BeforeEach
    void setUp() {
        service = new ServiceBatchOrchestrationServiceService();
        controller = new ServiceBatchOrchestrationServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/service_batch_orchestration_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("service_batch-orchestration-service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/service_batch_orchestration_service/servicebatchorchestrationservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        ServiceBatchOrchestrationServiceRequest request = new ServiceBatchOrchestrationServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<ServiceBatchOrchestrationServiceResponse> response = controller.handleServiceBatchOrchestrationService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
