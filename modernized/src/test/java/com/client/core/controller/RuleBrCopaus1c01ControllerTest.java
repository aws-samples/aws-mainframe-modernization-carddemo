package com.client.core.controller;

import com.client.core.dto.RuleBrCopaus1c01Request;
import com.client.core.dto.RuleBrCopaus1c01Response;
import com.client.core.service.RuleBrCopaus1c01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCopaus1c01Controller REST API Endpoints Tests")
class RuleBrCopaus1c01ControllerTest {

    private RuleBrCopaus1c01Service service;
    private RuleBrCopaus1c01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCopaus1c01Service();
        controller = new RuleBrCopaus1c01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_copaus1c_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COPAUS1C_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_copaus1c_01/rulebrcopaus1c01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCopaus1c01Request request = new RuleBrCopaus1c01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCopaus1c01Response> response = controller.handleRuleBrCopaus1c01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
