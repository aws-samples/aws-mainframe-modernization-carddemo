package com.client.core.controller;

import com.client.core.dto.RuleBrCobtupdt01Request;
import com.client.core.dto.RuleBrCobtupdt01Response;
import com.client.core.service.RuleBrCobtupdt01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCobtupdt01Controller REST API Endpoints Tests")
class RuleBrCobtupdt01ControllerTest {

    private RuleBrCobtupdt01Service service;
    private RuleBrCobtupdt01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCobtupdt01Service();
        controller = new RuleBrCobtupdt01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_cobtupdt_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COBTUPDT_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_cobtupdt_01/rulebrcobtupdt01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCobtupdt01Request request = new RuleBrCobtupdt01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCobtupdt01Response> response = controller.handleRuleBrCobtupdt01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
