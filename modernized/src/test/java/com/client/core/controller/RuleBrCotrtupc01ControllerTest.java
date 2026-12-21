package com.client.core.controller;

import com.client.core.dto.RuleBrCotrtupc01Request;
import com.client.core.dto.RuleBrCotrtupc01Response;
import com.client.core.service.RuleBrCotrtupc01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCotrtupc01Controller REST API Endpoints Tests")
class RuleBrCotrtupc01ControllerTest {

    private RuleBrCotrtupc01Service service;
    private RuleBrCotrtupc01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCotrtupc01Service();
        controller = new RuleBrCotrtupc01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_cotrtupc_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COTRTUPC_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_cotrtupc_01/rulebrcotrtupc01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCotrtupc01Request request = new RuleBrCotrtupc01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCotrtupc01Response> response = controller.handleRuleBrCotrtupc01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
