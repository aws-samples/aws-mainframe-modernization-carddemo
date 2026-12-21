package com.client.core.controller;

import com.client.core.dto.TargetCbimportBatchJobConfigRequest;
import com.client.core.dto.TargetCbimportBatchJobConfigResponse;
import com.client.core.service.TargetCbimportBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbimportBatchJobConfigController REST API Endpoints Tests")
class TargetCbimportBatchJobConfigControllerTest {

    private TargetCbimportBatchJobConfigService service;
    private TargetCbimportBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbimportBatchJobConfigService();
        controller = new TargetCbimportBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbimportbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_CbimportBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbimportbatchjobconfig/targetcbimportbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbimportBatchJobConfigRequest request = new TargetCbimportBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbimportBatchJobConfigResponse> response = controller.handleTargetCbimportbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
