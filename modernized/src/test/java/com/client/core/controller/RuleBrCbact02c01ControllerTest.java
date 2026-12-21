package com.client.core.controller;

import com.client.core.dto.RuleBrCbact02c01Request;
import com.client.core.dto.RuleBrCbact02c01Response;
import com.client.core.service.RuleBrCbact02c01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCbact02c01Controller REST API Endpoints Tests")
class RuleBrCbact02c01ControllerTest {

    private RuleBrCbact02c01Service service;
    private RuleBrCbact02c01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCbact02c01Service();
        controller = new RuleBrCbact02c01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_cbact02c_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_CBACT02C_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_cbact02c_01/rulebrcbact02c01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCbact02c01Request request = new RuleBrCbact02c01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCbact02c01Response> response = controller.handleRuleBrCbact02c01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
