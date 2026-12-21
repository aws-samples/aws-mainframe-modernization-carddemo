package com.client.core.controller;

import com.client.core.dto.RuleBrCbpaup0c01Request;
import com.client.core.dto.RuleBrCbpaup0c01Response;
import com.client.core.service.RuleBrCbpaup0c01Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCbpaup0c01Controller REST API Endpoints Tests")
class RuleBrCbpaup0c01ControllerTest {

    private RuleBrCbpaup0c01Service service;
    private RuleBrCbpaup0c01Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCbpaup0c01Service();
        controller = new RuleBrCbpaup0c01Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_cbpaup0c_01/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_CBPAUP0C_01", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_cbpaup0c_01/rulebrcbpaup0c01001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCbpaup0c01Request request = new RuleBrCbpaup0c01Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCbpaup0c01Response> response = controller.handleRuleBrCbpaup0c01001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
