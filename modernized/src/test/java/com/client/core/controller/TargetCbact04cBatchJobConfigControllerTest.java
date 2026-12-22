package com.client.core.controller;

import com.client.core.dto.TargetCbact04cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact04cBatchJobConfigResponse;
import com.client.core.service.TargetCbact04cBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbact04cBatchJobConfigController REST API Endpoints Tests")
class TargetCbact04cBatchJobConfigControllerTest {

    private TargetCbact04cBatchJobConfigService service;
    private TargetCbact04cBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbact04cBatchJobConfigService();
        controller = new TargetCbact04cBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbact04cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbact04cBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbact04cbatchjobconfig/targetcbact04cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbact04cBatchJobConfigRequest request = new TargetCbact04cBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbact04cBatchJobConfigResponse> response = controller.handleTargetCbact04cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
