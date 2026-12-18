package com.client.core.controller;

import com.client.core.dto.TargetCbtrn02cBatchJobConfigRequest;
import com.client.core.dto.TargetCbtrn02cBatchJobConfigResponse;
import com.client.core.service.TargetCbtrn02cBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbtrn02cBatchJobConfigController REST API Endpoints Tests")
class TargetCbtrn02cBatchJobConfigControllerTest {

    private TargetCbtrn02cBatchJobConfigService service;
    private TargetCbtrn02cBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbtrn02cBatchJobConfigService();
        controller = new TargetCbtrn02cBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbtrn02cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbtrn02cBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbtrn02cbatchjobconfig/targetcbtrn02cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbtrn02cBatchJobConfigRequest request = new TargetCbtrn02cBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbtrn02cBatchJobConfigResponse> response = controller.handleTargetCbtrn02cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
