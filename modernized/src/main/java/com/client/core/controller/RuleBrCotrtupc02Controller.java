package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrCotrtupc02Request;
import com.client.core.dto.RuleBrCotrtupc02Response;
import com.client.core.service.RuleBrCotrtupc02Service;
import com.client.core.service.RuleBrCotrtupc02Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrCotrtupc02Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_COTRTUPC_02
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_cotrtupc_02")
@Tag(name = "RuleBrCotrtupc02Controller", description = "REST API Controller for rule_BR_COTRTUPC_02")
public class RuleBrCotrtupc02Controller {

    private final RuleBrCotrtupc02Service service;

    public RuleBrCotrtupc02Controller(RuleBrCotrtupc02Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrCotrtupc02Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrcotrtupc02001")
    @Operation(summary = "Execute rule_BR_COTRTUPC_02 Transaction Processing", description = "Endpoint invoking RuleBrCotrtupc02Service#executeRuleBrCotrtupc02001 (Rule BR-RULE_BR_COTRTUPC_02-001)")
    public ResponseEntity<RuleBrCotrtupc02Response> handleRuleBrCotrtupc02001(@Valid @RequestBody(required = false) RuleBrCotrtupc02Request request) {
        log.info("REST POST /api/v1/core/rule_br_cotrtupc_02/rulebrcotrtupc02001 invoked");
        RuleBrCotrtupc02Response result = service.executeRuleBrCotrtupc02001(request);
        return ResponseEntity.ok(result);
    }
}
