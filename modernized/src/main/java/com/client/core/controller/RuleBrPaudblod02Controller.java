package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrPaudblod02Request;
import com.client.core.dto.RuleBrPaudblod02Response;
import com.client.core.service.RuleBrPaudblod02Service;
import com.client.core.service.RuleBrPaudblod02Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrPaudblod02Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_PAUDBLOD_02
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_paudblod_02")
@Tag(name = "RuleBrPaudblod02Controller", description = "REST API Controller for rule_BR_PAUDBLOD_02")
public class RuleBrPaudblod02Controller {

    private final RuleBrPaudblod02Service service;

    public RuleBrPaudblod02Controller(RuleBrPaudblod02Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrPaudblod02Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrpaudblod02001")
    @Operation(summary = "Execute rule_BR_PAUDBLOD_02 Transaction Processing", description = "Endpoint invoking RuleBrPaudblod02Service#executeRuleBrPaudblod02001 (Rule BR-RULE_BR_PAUDBLOD_02-001)")
    public ResponseEntity<RuleBrPaudblod02Response> handleRuleBrPaudblod02001(@Valid @RequestBody(required = false) RuleBrPaudblod02Request request) {
        log.info("REST POST /api/v1/core/rule_br_paudblod_02/rulebrpaudblod02001 invoked");
        RuleBrPaudblod02Response result = service.executeRuleBrPaudblod02001(request);
        return ResponseEntity.ok(result);
    }
}
