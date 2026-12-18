package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrCotrtupc01Request;
import com.client.core.dto.RuleBrCotrtupc01Response;
import com.client.core.service.RuleBrCotrtupc01Service;
import com.client.core.service.RuleBrCotrtupc01Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrCotrtupc01Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_COTRTUPC_01
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_cotrtupc_01")
@Tag(name = "RuleBrCotrtupc01Controller", description = "REST API Controller for rule_BR_COTRTUPC_01")
public class RuleBrCotrtupc01Controller {

    private final RuleBrCotrtupc01Service service;

    public RuleBrCotrtupc01Controller(RuleBrCotrtupc01Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrCotrtupc01Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrcotrtupc01001")
    @Operation(summary = "Execute rule_BR_COTRTUPC_01 Transaction Processing", description = "Endpoint invoking RuleBrCotrtupc01Service#executeRuleBrCotrtupc01001 (Rule BR-RULE_BR_COTRTUPC_01-001)")
    public ResponseEntity<RuleBrCotrtupc01Response> handleRuleBrCotrtupc01001(@Valid @RequestBody(required = false) RuleBrCotrtupc01Request request) {
        log.info("REST POST /api/v1/core/rule_br_cotrtupc_01/rulebrcotrtupc01001 invoked");
        RuleBrCotrtupc01Response result = service.executeRuleBrCotrtupc01001(request);
        return ResponseEntity.ok(result);
    }
}
