package com.client.core.controller;

import com.client.core.dto.RuleBrPaudbunl01Request;
import com.client.core.dto.RuleBrPaudbunl01Response;
import com.client.core.service.RuleBrPaudbunl01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrPaudbunl01Controller REST API Endpoints Tests")
class RuleBrPaudbunl01ControllerTest {

    private RuleBrPaudbunl01Service service;
    private RuleBrPaudbunl01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrPaudbunl01Service();
        controller = new RuleBrPaudbunl01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_paudbunl_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_PAUDBUNL_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_paudbunl_01/rulebrpaudbunl01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrPaudbunl01Request request = new RuleBrPaudbunl01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrPaudbunl01Response> response = controller.handleRuleBrPaudbunl01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
