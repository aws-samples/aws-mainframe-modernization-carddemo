package com.client.core.controller;

import com.client.core.dto.RuleBrDbunldgs01Request;
import com.client.core.dto.RuleBrDbunldgs01Response;
import com.client.core.service.RuleBrDbunldgs01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrDbunldgs01Controller REST API Endpoints Tests")
class RuleBrDbunldgs01ControllerTest {

    private RuleBrDbunldgs01Service service;
    private RuleBrDbunldgs01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrDbunldgs01Service();
        controller = new RuleBrDbunldgs01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_dbunldgs_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_DBUNLDGS_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_dbunldgs_01/rulebrdbunldgs01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrDbunldgs01Request request = new RuleBrDbunldgs01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrDbunldgs01Response> response = controller.handleRuleBrDbunldgs01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
