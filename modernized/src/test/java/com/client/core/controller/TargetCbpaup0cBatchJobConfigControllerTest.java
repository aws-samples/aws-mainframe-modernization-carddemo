package com.client.core.controller;

import com.client.core.dto.TargetCbpaup0cBatchJobConfigRequest;
import com.client.core.dto.TargetCbpaup0cBatchJobConfigResponse;
import com.client.core.service.TargetCbpaup0cBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbpaup0cBatchJobConfigController REST API Endpoints Tests")
class TargetCbpaup0cBatchJobConfigControllerTest {

    private TargetCbpaup0cBatchJobConfigService service;
    private TargetCbpaup0cBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbpaup0cBatchJobConfigService();
        controller = new TargetCbpaup0cBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbpaup0cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbpaup0cBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbpaup0cbatchjobconfig/targetcbpaup0cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbpaup0cBatchJobConfigRequest request = new TargetCbpaup0cBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbpaup0cBatchJobConfigResponse> response = controller.handleTargetCbpaup0cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
