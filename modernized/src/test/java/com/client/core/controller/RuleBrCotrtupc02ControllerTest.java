package com.client.core.controller;

import com.client.core.dto.RuleBrCotrtupc02Request;
import com.client.core.dto.RuleBrCotrtupc02Response;
import com.client.core.service.RuleBrCotrtupc02Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCotrtupc02Controller REST API Endpoints Tests")
class RuleBrCotrtupc02ControllerTest {

    private RuleBrCotrtupc02Service service;
    private RuleBrCotrtupc02Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCotrtupc02Service();
        controller = new RuleBrCotrtupc02Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_cotrtupc_02/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COTRTUPC_02", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_cotrtupc_02/rulebrcotrtupc02001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCotrtupc02Request request = new RuleBrCotrtupc02Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCotrtupc02Response> response = controller.handleRuleBrCotrtupc02001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
