package com.client.core.controller;

import com.client.core.dto.RuleBrCopaus2c01Request;
import com.client.core.dto.RuleBrCopaus2c01Response;
import com.client.core.service.RuleBrCopaus2c01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCopaus2c01Controller REST API Endpoints Tests")
class RuleBrCopaus2c01ControllerTest {

    private RuleBrCopaus2c01Service service;
    private RuleBrCopaus2c01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCopaus2c01Service();
        controller = new RuleBrCopaus2c01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_copaus2c_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COPAUS2C_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_copaus2c_01/rulebrcopaus2c01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCopaus2c01Request request = new RuleBrCopaus2c01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCopaus2c01Response> response = controller.handleRuleBrCopaus2c01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
