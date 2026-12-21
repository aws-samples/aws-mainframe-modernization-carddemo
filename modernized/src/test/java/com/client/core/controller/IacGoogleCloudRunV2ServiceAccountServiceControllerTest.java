package com.client.core.controller;

import com.client.core.dto.IacGoogleCloudRunV2ServiceAccountServiceRequest;
import com.client.core.dto.IacGoogleCloudRunV2ServiceAccountServiceResponse;
import com.client.core.service.IacGoogleCloudRunV2ServiceAccountServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("IacGoogleCloudRunV2ServiceAccountServiceController REST API Endpoints Tests")
class IacGoogleCloudRunV2ServiceAccountServiceControllerTest {

    private IacGoogleCloudRunV2ServiceAccountServiceService service;
    private IacGoogleCloudRunV2ServiceAccountServiceController controller;

    @BeforeEach
    void setUp() {
        service = new IacGoogleCloudRunV2ServiceAccountServiceService();
        controller = new IacGoogleCloudRunV2ServiceAccountServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/iac_google_cloud_run_v2_service_account_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("iac_google_cloud_run_v2_service_account_service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/iac_google_cloud_run_v2_service_account_service/iacgooglecloudrunv2serviceaccountservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        IacGoogleCloudRunV2ServiceAccountServiceRequest request = new IacGoogleCloudRunV2ServiceAccountServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<IacGoogleCloudRunV2ServiceAccountServiceResponse> response = controller.handleIacGoogleCloudRunV2ServiceAccountService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
