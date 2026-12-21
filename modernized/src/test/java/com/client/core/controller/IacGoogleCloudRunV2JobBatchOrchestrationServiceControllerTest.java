package com.client.core.controller;

import com.client.core.dto.IacGoogleCloudRunV2JobBatchOrchestrationServiceRequest;
import com.client.core.dto.IacGoogleCloudRunV2JobBatchOrchestrationServiceResponse;
import com.client.core.service.IacGoogleCloudRunV2JobBatchOrchestrationServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("IacGoogleCloudRunV2JobBatchOrchestrationServiceController REST API Endpoints Tests")
class IacGoogleCloudRunV2JobBatchOrchestrationServiceControllerTest {

    private IacGoogleCloudRunV2JobBatchOrchestrationServiceService service;
    private IacGoogleCloudRunV2JobBatchOrchestrationServiceController controller;

    @BeforeEach
    void setUp() {
        service = new IacGoogleCloudRunV2JobBatchOrchestrationServiceService();
        controller = new IacGoogleCloudRunV2JobBatchOrchestrationServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/iac_google_cloud_run_v2_job_batch_orchestration_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("iac_google_cloud_run_v2_job_batch_orchestration_service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/iac_google_cloud_run_v2_job_batch_orchestration_service/iacgooglecloudrunv2jobbatchorchestrationservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        IacGoogleCloudRunV2JobBatchOrchestrationServiceRequest request = new IacGoogleCloudRunV2JobBatchOrchestrationServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<IacGoogleCloudRunV2JobBatchOrchestrationServiceResponse> response = controller.handleIacGoogleCloudRunV2JobBatchOrchestrationService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
