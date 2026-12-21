package com.client.core.controller;

import com.client.core.dto.TargetCbexportBatchJobConfigRequest;
import com.client.core.dto.TargetCbexportBatchJobConfigResponse;
import com.client.core.service.TargetCbexportBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbexportBatchJobConfigController REST API Endpoints Tests")
class TargetCbexportBatchJobConfigControllerTest {

    private TargetCbexportBatchJobConfigService service;
    private TargetCbexportBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbexportBatchJobConfigService();
        controller = new TargetCbexportBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbexportbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CbexportBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbexportbatchjobconfig/targetcbexportbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbexportBatchJobConfigRequest request = new TargetCbexportBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbexportBatchJobConfigResponse> response = controller.handleTargetCbexportbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
