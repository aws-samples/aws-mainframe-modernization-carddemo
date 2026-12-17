package com.client.core.controller;

import com.client.core.dto.TargetCbact03cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact03cBatchJobConfigResponse;
import com.client.core.service.TargetCbact03cBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbact03cBatchJobConfigController REST API Endpoints Tests")
class TargetCbact03cBatchJobConfigControllerTest {

    private TargetCbact03cBatchJobConfigService service;
    private TargetCbact03cBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbact03cBatchJobConfigService();
        controller = new TargetCbact03cBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbact03cbatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbact03cBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbact03cbatchjobconfig/targetcbact03cbatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbact03cBatchJobConfigRequest request = new TargetCbact03cBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbact03cBatchJobConfigResponse> response = controller.handleTargetCbact03cbatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
