package com.client.core.controller;

import com.client.core.dto.RuleBrCodate0102Request;
import com.client.core.dto.RuleBrCodate0102Response;
import com.client.core.service.RuleBrCodate0102Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCodate0102Controller REST API Endpoints Tests")
class RuleBrCodate0102ControllerTest {

    private RuleBrCodate0102Service service;
    private RuleBrCodate0102Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCodate0102Service();
        controller = new RuleBrCodate0102Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_codate01_02/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_CODATE01_02", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_codate01_02/rulebrcodate0102001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCodate0102Request request = new RuleBrCodate0102Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCodate0102Response> response = controller.handleRuleBrCodate0102001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
