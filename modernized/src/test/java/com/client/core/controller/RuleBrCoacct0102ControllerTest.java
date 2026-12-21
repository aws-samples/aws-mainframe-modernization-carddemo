package com.client.core.controller;

import com.client.core.dto.RuleBrCoacct0102Request;
import com.client.core.dto.RuleBrCoacct0102Response;
import com.client.core.service.RuleBrCoacct0102Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCoacct0102Controller REST API Endpoints Tests")
class RuleBrCoacct0102ControllerTest {

    private RuleBrCoacct0102Service service;
    private RuleBrCoacct0102Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCoacct0102Service();
        controller = new RuleBrCoacct0102Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_coacct01_02/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COACCT01_02", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_coacct01_02/rulebrcoacct0102001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCoacct0102Request request = new RuleBrCoacct0102Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCoacct0102Response> response = controller.handleRuleBrCoacct0102001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
