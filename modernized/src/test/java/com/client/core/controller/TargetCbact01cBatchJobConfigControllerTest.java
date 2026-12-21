package com.client.core.controller;

import com.client.core.dto.TargetCbact01cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact01cBatchJobConfigResponse;
import com.client.core.service.TargetCbact01cBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbact01cBatchJobConfigController REST API Endpoints Tests")
class TargetCbact01cBatchJobConfigControllerTest {

    private TargetCbact01cBatchJobConfigService service;
    private TargetCbact01cBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbact01cBatchJobConfigService();
        controller = new TargetCbact01cBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbact01cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbact01cBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbact01cbatchjobconfig/targetcbact01cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbact01cBatchJobConfigRequest request = new TargetCbact01cBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbact01cBatchJobConfigResponse> response = controller.handleTargetCbact01cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
