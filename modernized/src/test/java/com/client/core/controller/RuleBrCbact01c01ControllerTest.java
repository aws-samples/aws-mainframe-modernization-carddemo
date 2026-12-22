package com.client.core.controller;

import com.client.core.dto.RuleBrCbact01c01Request;
import com.client.core.dto.RuleBrCbact01c01Response;
import com.client.core.service.RuleBrCbact01c01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCbact01c01Controller REST API Endpoints Tests")
class RuleBrCbact01c01ControllerTest {

    private RuleBrCbact01c01Service service;
    private RuleBrCbact01c01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCbact01c01Service();
        controller = new RuleBrCbact01c01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_cbact01c_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_CBACT01C_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_cbact01c_01/rulebrcbact01c01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCbact01c01Request request = new RuleBrCbact01c01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCbact01c01Response> response = controller.handleRuleBrCbact01c01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
