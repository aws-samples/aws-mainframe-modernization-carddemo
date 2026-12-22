package com.client.core.controller;

import com.client.core.dto.TargetCbstm03aBatchJobConfigRequest;
import com.client.core.dto.TargetCbstm03aBatchJobConfigResponse;
import com.client.core.service.TargetCbstm03aBatchJobConfigService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("TargetCbstm03aBatchJobConfigController REST API Endpoints Tests")
class TargetCbstm03aBatchJobConfigControllerTest {

    private TargetCbstm03aBatchJobConfigService service;
    private TargetCbstm03aBatchJobConfigController controller;

    @BeforeEach
    void setUp() {
        service = new TargetCbstm03aBatchJobConfigService();
        controller = new TargetCbstm03aBatchJobConfigController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/target_cbstm03abatchjobconfig/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("target_Cbstm03aBatchJobConfig", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/target_cbstm03abatchjobconfig/targetcbstm03abatchjobconfig001 returns HTTP 200")
    void testActionEndpoint_Success() {
        TargetCbstm03aBatchJobConfigRequest request = new TargetCbstm03aBatchJobConfigRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<TargetCbstm03aBatchJobConfigResponse> response = controller.handleTargetCbstm03abatchjobconfig001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
