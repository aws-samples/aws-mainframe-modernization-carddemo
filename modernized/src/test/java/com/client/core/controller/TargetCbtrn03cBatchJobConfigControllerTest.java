package com.client.core.controller;

import com.client.core.dto.TargetCbtrn03cBatchJobConfigRequest;
import com.client.core.dto.TargetCbtrn03cBatchJobConfigResponse;
import com.client.core.service.TargetCbtrn03cBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbtrn03cBatchJobConfigController REST API Endpoints Tests")
class TargetCbtrn03cBatchJobConfigControllerTest {

    private TargetCbtrn03cBatchJobConfigService service;
    private TargetCbtrn03cBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbtrn03cBatchJobConfigService();
        controller = new TargetCbtrn03cBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbtrn03cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbtrn03cBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbtrn03cbatchjobconfig/targetcbtrn03cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbtrn03cBatchJobConfigRequest request = new TargetCbtrn03cBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbtrn03cBatchJobConfigResponse> response = controller.handleTargetCbtrn03cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
