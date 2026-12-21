package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrDbunldgs01Request;
import com.client.core.dto.RuleBrDbunldgs01Response;
import com.client.core.service.RuleBrDbunldgs01Service;
import com.client.core.service.RuleBrDbunldgs01Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrDbunldgs01Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_DBUNLDGS_01
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_dbunldgs_01")
@Tag(name = "RuleBrDbunldgs01Controller", description = "REST API Controller for rule_BR_DBUNLDGS_01")
public class RuleBrDbunldgs01Controller {

    private final RuleBrDbunldgs01Service service;

    public RuleBrDbunldgs01Controller(RuleBrDbunldgs01Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrDbunldgs01Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrdbunldgs01001")
    @Operation(summary = "Execute rule_BR_DBUNLDGS_01 Transaction Processing", description = "Endpoint invoking RuleBrDbunldgs01Service#executeRuleBrDbunldgs01001 (Rule BR-RULE_BR_DBUNLDGS_01-001)")
    public ResponseEntity<RuleBrDbunldgs01Response> handleRuleBrDbunldgs01001(@Valid @RequestBody(required = false) RuleBrDbunldgs01Request request) {
        log.info("REST POST /api/v1/core/rule_br_dbunldgs_01/rulebrdbunldgs01001 invoked");
        RuleBrDbunldgs01Response result = service.executeRuleBrDbunldgs01001(request);
        return ResponseEntity.ok(result);
    }
}
