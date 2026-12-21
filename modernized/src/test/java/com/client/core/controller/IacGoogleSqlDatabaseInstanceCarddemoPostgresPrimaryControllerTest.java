package com.client.core.controller;

import com.client.core.dto.IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryRequest;
import com.client.core.dto.IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryResponse;
import com.client.core.service.IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import java.math.BigDecimal;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.*;

@DisplayName("IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryController REST API Endpoints Tests")
class IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryControllerTest {

    private IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryService service;
    private IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryController controller;

    @BeforeEach
    void setUp() {
        service = new IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryService();
        controller = new IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryController(service);
    }

    @Test
    @DisplayName("GET /api/v1/core/iac_google_sql_database_instance_carddemo_postgres_primary/health returns HTTP 200 and status ACTIVE")
    void testHealthEndpoint() {
        ResponseEntity<Map<String, Object>> response = controller.getHealth();
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals("ACTIVE", response.getBody().get("status"));
        assertEquals("iac_google_sql_database_instance_carddemo_postgres_primary", response.getBody().get("moduleId"));
    }

    @Test
    @DisplayName("POST /api/v1/core/iac_google_sql_database_instance_carddemo_postgres_primary/iacgooglesqldatabaseinstancecarddemopostgresprimary001 returns HTTP 200")
    void testActionEndpoint_Success() {
        IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryRequest request = new IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryRequest(
            "00000000001",
            new BigDecimal("150.00"),
            "DEBIT",
            "TXN-1001",
            Map.of()
        );
        ResponseEntity<IacGoogleSqlDatabaseInstanceCarddemoPostgresPrimaryResponse> response = controller.handleIacGoogleSqlDatabaseInstanceCarddemoPostgresPrimary001(request);
        assertNotNull(response);
        assertEquals(HttpStatus.OK, response.getStatusCode());
        assertNotNull(response.getBody());
        assertTrue(response.getBody().status().equals("SUCCESS") || response.getBody().status().equals("UNTRANSLATED"));
    }
}
