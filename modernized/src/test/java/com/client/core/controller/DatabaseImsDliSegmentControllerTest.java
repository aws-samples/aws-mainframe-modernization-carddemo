package com.client.core.controller;

import com.client.core.dto.DatabaseImsDliSegmentRequest;
import com.client.core.dto.DatabaseImsDliSegmentResponse;
import com.client.core.service.DatabaseImsDliSegmentService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("DatabaseImsDliSegmentController REST API Endpoints Tests")
class DatabaseImsDliSegmentControllerTest {

    private DatabaseImsDliSegmentService service;
    private DatabaseImsDliSegmentController controller;

    @BeforeEach
    void setUp() {
        service = new DatabaseImsDliSegmentService();
        controller = new DatabaseImsDliSegmentController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/database_ims_dli_segment/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("database:IMS_DLI_SEGMENT", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/database_ims_dli_segment/databaseimsdlisegment001 returns HTTP 200")
    void testActionEndpoint_Success() {
        DatabaseImsDliSegmentRequest request = new DatabaseImsDliSegmentRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<DatabaseImsDliSegmentResponse> response = controller.handleDatabaseImsDliSegment001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
