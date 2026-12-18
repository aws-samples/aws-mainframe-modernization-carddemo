package com.client.core.controller;

import com.client.core.dto.ServiceAuthAdminServiceRequest;
import com.client.core.dto.ServiceAuthAdminServiceResponse;
import com.client.core.service.ServiceAuthAdminServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("ServiceAuthAdminServiceController REST API Endpoints Tests")
class ServiceAuthAdminServiceControllerTest {

    private ServiceAuthAdminServiceService service;
    private ServiceAuthAdminServiceController controller;

    @BeforeEach
    void setUp() {
        service = new ServiceAuthAdminServiceService();
        controller = new ServiceAuthAdminServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/service_auth_admin_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("service_auth-admin-service", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/service_auth_admin_service/serviceauthadminservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        ServiceAuthAdminServiceRequest request = new ServiceAuthAdminServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<ServiceAuthAdminServiceResponse> response = controller.handleServiceAuthAdminService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
