package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrPaudblod01Request;
import com.client.core.dto.RuleBrPaudblod01Response;
import com.client.core.service.RuleBrPaudblod01Service;
import com.client.core.service.RuleBrPaudblod01Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrPaudblod01Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_PAUDBLOD_01
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_paudblod_01")
@Tag(name = "RuleBrPaudblod01Controller", description = "REST API Controller for rule_BR_PAUDBLOD_01")
public class RuleBrPaudblod01Controller {

    private final RuleBrPaudblod01Service service;

    public RuleBrPaudblod01Controller(RuleBrPaudblod01Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrPaudblod01Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrpaudblod01001")
    @Operation(summary = "Execute rule_BR_PAUDBLOD_01 Transaction Processing", description = "Endpoint invoking RuleBrPaudblod01Service#executeRuleBrPaudblod01001 (Rule BR-RULE_BR_PAUDBLOD_01-001)")
    public ResponseEntity<RuleBrPaudblod01Response> handleRuleBrPaudblod01001(@Valid @RequestBody(required = false) RuleBrPaudblod01Request request) {
        log.info("REST POST /api/v1/core/rule_br_paudblod_01/rulebrpaudblod01001 invoked");
        RuleBrPaudblod01Response result = service.executeRuleBrPaudblod01001(request);
        return ResponseEntity.ok(result);
    }
}
