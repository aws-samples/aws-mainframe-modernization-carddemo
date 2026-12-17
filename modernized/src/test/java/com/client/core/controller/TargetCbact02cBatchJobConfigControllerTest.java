package com.client.core.controller;

import com.client.core.dto.TargetCbact02cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact02cBatchJobConfigResponse;
import com.client.core.service.TargetCbact02cBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbact02cBatchJobConfigController REST API Endpoints Tests")
class TargetCbact02cBatchJobConfigControllerTest {

    private TargetCbact02cBatchJobConfigService service;
    private TargetCbact02cBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbact02cBatchJobConfigService();
        controller = new TargetCbact02cBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbact02cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbact02cBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbact02cbatchjobconfig/targetcbact02cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbact02cBatchJobConfigRequest request = new TargetCbact02cBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbact02cBatchJobConfigResponse> response = controller.handleTargetCbact02cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
