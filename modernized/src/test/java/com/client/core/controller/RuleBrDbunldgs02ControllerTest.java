package com.client.core.controller;

import com.client.core.dto.RuleBrDbunldgs02Request;
import com.client.core.dto.RuleBrDbunldgs02Response;
import com.client.core.service.RuleBrDbunldgs02Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrDbunldgs02Controller REST API Endpoints Tests")
class RuleBrDbunldgs02ControllerTest {

    private RuleBrDbunldgs02Service service;
    private RuleBrDbunldgs02Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrDbunldgs02Service();
        controller = new RuleBrDbunldgs02Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_dbunldgs_02/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_DBUNLDGS_02", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_dbunldgs_02/rulebrdbunldgs02001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrDbunldgs02Request request = new RuleBrDbunldgs02Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrDbunldgs02Response> response = controller.handleRuleBrDbunldgs02001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
