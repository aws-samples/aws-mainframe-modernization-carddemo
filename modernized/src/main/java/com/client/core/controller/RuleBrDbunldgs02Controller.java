package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrDbunldgs02Request;
import com.client.core.dto.RuleBrDbunldgs02Response;
import com.client.core.service.RuleBrDbunldgs02Service;
import com.client.core.service.RuleBrDbunldgs02Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrDbunldgs02Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_DBUNLDGS_02
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_dbunldgs_02")
@Tag(name = "RuleBrDbunldgs02Controller", description = "REST API Controller for rule_BR_DBUNLDGS_02")
public class RuleBrDbunldgs02Controller {

    private final RuleBrDbunldgs02Service service;

    public RuleBrDbunldgs02Controller(RuleBrDbunldgs02Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrDbunldgs02Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrdbunldgs02001")
    @Operation(summary = "Execute rule_BR_DBUNLDGS_02 Transaction Processing", description = "Endpoint invoking RuleBrDbunldgs02Service#executeRuleBrDbunldgs02001 (Rule BR-RULE_BR_DBUNLDGS_02-001)")
    public ResponseEntity<RuleBrDbunldgs02Response> handleRuleBrDbunldgs02001(@Valid @RequestBody(required = false) RuleBrDbunldgs02Request request) {
        log.info("REST POST /api/v1/core/rule_br_dbunldgs_02/rulebrdbunldgs02001 invoked");
        RuleBrDbunldgs02Response result = service.executeRuleBrDbunldgs02001(request);
        return ResponseEntity.ok(result);
    }
}
