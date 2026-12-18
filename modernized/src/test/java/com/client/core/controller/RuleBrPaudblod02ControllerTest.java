package com.client.core.controller;

import com.client.core.dto.RuleBrPaudblod02Request;
import com.client.core.dto.RuleBrPaudblod02Response;
import com.client.core.service.RuleBrPaudblod02Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrPaudblod02Controller REST API Endpoints Tests")
class RuleBrPaudblod02ControllerTest {

    private RuleBrPaudblod02Service service;
    private RuleBrPaudblod02Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrPaudblod02Service();
        controller = new RuleBrPaudblod02Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_paudblod_02/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_PAUDBLOD_02", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_paudblod_02/rulebrpaudblod02001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrPaudblod02Request request = new RuleBrPaudblod02Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrPaudblod02Response> response = controller.handleRuleBrPaudblod02001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
