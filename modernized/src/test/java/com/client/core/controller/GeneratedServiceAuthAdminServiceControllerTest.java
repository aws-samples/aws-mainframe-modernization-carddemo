package com.client.core.controller;

import com.client.core.dto.GeneratedServiceAuthAdminServiceRequest;
import com.client.core.dto.GeneratedServiceAuthAdminServiceResponse;
import com.client.core.service.GeneratedServiceAuthAdminServiceService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("GeneratedServiceAuthAdminServiceController REST API Endpoints Tests")
class GeneratedServiceAuthAdminServiceControllerTest {

    private GeneratedServiceAuthAdminServiceService service;
    private GeneratedServiceAuthAdminServiceController controller;

    @BeforeEach
    void setUp() {
        service = new GeneratedServiceAuthAdminServiceService();
        controller = new GeneratedServiceAuthAdminServiceController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/generated_service_auth_admin_service/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("generated_service:AUTH-ADMIN-SERVICE", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/generated_service_auth_admin_service/generatedserviceauthadminservice001 returns HTTP 200")
    void testActionEndpoint_Success() {
        GeneratedServiceAuthAdminServiceRequest request = new GeneratedServiceAuthAdminServiceRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<GeneratedServiceAuthAdminServiceResponse> response = controller.handleGeneratedServiceAuthAdminService001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
