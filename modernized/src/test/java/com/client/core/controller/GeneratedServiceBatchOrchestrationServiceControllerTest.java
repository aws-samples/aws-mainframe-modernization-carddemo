package com.client.core.controller;

import com.client.core.dto.GeneratedServiceBatchOrchestrationServiceRequest;
import com.client.core.dto.GeneratedServiceBatchOrchestrationServiceResponse;
import com.client.core.service.GeneratedServiceBatchOrchestrationServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceBatchOrchestrationServiceController REST API Endpoints Tests")
class GeneratedServiceBatchOrchestrationServiceControllerTest {

    private GeneratedServiceBatchOrchestrationServiceService service;
    private GeneratedServiceBatchOrchestrationServiceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceBatchOrchestrationServiceService();
        controller = new GeneratedServiceBatchOrchestrationServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_batch_orchestration_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:BATCH-ORCHESTRATION-SERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_batch_orchestration_service/generatedservicebatchorchestrationservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceBatchOrchestrationServiceRequest request = new GeneratedServiceBatchOrchestrationServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceBatchOrchestrationServiceResponse> response = controller.handleGeneratedServiceBatchOrchestrationService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
