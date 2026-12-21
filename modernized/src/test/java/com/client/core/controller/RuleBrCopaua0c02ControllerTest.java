package com.client.core.controller;

import com.client.core.dto.RuleBrCopaua0c02Request;
import com.client.core.dto.RuleBrCopaua0c02Response;
import com.client.core.service.RuleBrCopaua0c02Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCopaua0c02Controller REST API Endpoints Tests")
class RuleBrCopaua0c02ControllerTest {

    private RuleBrCopaua0c02Service service;
    private RuleBrCopaua0c02Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCopaua0c02Service();
        controller = new RuleBrCopaua0c02Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_copaua0c_02/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COPAUA0C_02", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_copaua0c_02/rulebrcopaua0c02001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCopaua0c02Request request = new RuleBrCopaua0c02Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCopaua0c02Response> response = controller.handleRuleBrCopaua0c02001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
