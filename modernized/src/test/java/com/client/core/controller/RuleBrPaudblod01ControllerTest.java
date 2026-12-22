package com.client.core.controller;

import com.client.core.dto.RuleBrPaudblod01Request;
import com.client.core.dto.RuleBrPaudblod01Response;
import com.client.core.service.RuleBrPaudblod01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrPaudblod01Controller REST API Endpoints Tests")
class RuleBrPaudblod01ControllerTest {

    private RuleBrPaudblod01Service service;
    private RuleBrPaudblod01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrPaudblod01Service();
        controller = new RuleBrPaudblod01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_paudblod_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_PAUDBLOD_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_paudblod_01/rulebrpaudblod01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrPaudblod01Request request = new RuleBrPaudblod01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrPaudblod01Response> response = controller.handleRuleBrPaudblod01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
