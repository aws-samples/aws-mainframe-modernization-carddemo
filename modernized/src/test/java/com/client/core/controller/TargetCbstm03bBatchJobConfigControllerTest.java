package com.client.core.controller;

import com.client.core.dto.TargetCbstm03bBatchJobConfigRequest;
import com.client.core.dto.TargetCbstm03bBatchJobConfigResponse;
import com.client.core.service.TargetCbstm03bBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbstm03bBatchJobConfigController REST API Endpoints Tests")
class TargetCbstm03bBatchJobConfigControllerTest {

    private TargetCbstm03bBatchJobConfigService service;
    private TargetCbstm03bBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbstm03bBatchJobConfigService();
        controller = new TargetCbstm03bBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbstm03bbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbstm03bBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbstm03bbatchjobconfig/targetcbstm03bbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbstm03bBatchJobConfigRequest request = new TargetCbstm03bBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbstm03bBatchJobConfigResponse> response = controller.handleTargetCbstm03bbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
