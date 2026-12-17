package com.client.core.controller;

import com.client.core.dto.RuleBrCodate0101Request;
import com.client.core.dto.RuleBrCodate0101Response;
import com.client.core.service.RuleBrCodate0101Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCodate0101Controller REST API Endpoints Tests")
class RuleBrCodate0101ControllerTest {

    private RuleBrCodate0101Service service;
    private RuleBrCodate0101Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCodate0101Service();
        controller = new RuleBrCodate0101Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_codate01_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_CODATE01_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_codate01_01/rulebrcodate0101001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCodate0101Request request = new RuleBrCodate0101Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCodate0101Response> response = controller.handleRuleBrCodate0101001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
