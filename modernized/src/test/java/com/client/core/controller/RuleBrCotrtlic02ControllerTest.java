package com.client.core.controller;

import com.client.core.dto.RuleBrCotrtlic02Request;
import com.client.core.dto.RuleBrCotrtlic02Response;
import com.client.core.service.RuleBrCotrtlic02Service;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("RuleBrCotrtlic02Controller REST API Endpoints Tests")
class RuleBrCotrtlic02ControllerTest {

    private RuleBrCotrtlic02Service service;
    private RuleBrCotrtlic02Controller controller;

    @BeforeEach
    void setUp() {
        service = new RuleBrCotrtlic02Service();
        controller = new RuleBrCotrtlic02Controller(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/rule_br_cotrtlic_02/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("rule_BR_COTRTLIC_02", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/rule_br_cotrtlic_02/rulebrcotrtlic02001 returns HTTP 200")
    void testActionEndpoint_Success() {
        RuleBrCotrtlic02Request request = new RuleBrCotrtlic02Request(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<RuleBrCotrtlic02Response> response = controller.handleRuleBrCotrtlic02001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
