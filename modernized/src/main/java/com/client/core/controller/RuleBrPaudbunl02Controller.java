package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrPaudbunl02Request;
import com.client.core.dto.RuleBrPaudbunl02Response;
import com.client.core.service.RuleBrPaudbunl02Service;
import com.client.core.service.RuleBrPaudbunl02Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrPaudbunl02Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_PAUDBUNL_02
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_paudbunl_02")
@Tag(name = "RuleBrPaudbunl02Controller", description = "REST API Controller for rule_BR_PAUDBUNL_02")
public class RuleBrPaudbunl02Controller {

    private final RuleBrPaudbunl02Service service;

    public RuleBrPaudbunl02Controller(RuleBrPaudbunl02Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrPaudbunl02Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrpaudbunl02001")
    @Operation(summary = "Execute rule_BR_PAUDBUNL_02 Transaction Processing", description = "Endpoint invoking RuleBrPaudbunl02Service#executeRuleBrPaudbunl02001 (Rule BR-RULE_BR_PAUDBUNL_02-001)")
    public ResponseEntity<RuleBrPaudbunl02Response> handleRuleBrPaudbunl02001(@Valid @RequestBody(required = false) RuleBrPaudbunl02Request request) {
        log.info("REST POST /api/v1/core/rule_br_paudbunl_02/rulebrpaudbunl02001 invoked");
        RuleBrPaudbunl02Response result = service.executeRuleBrPaudbunl02001(request);
        return ResponseEntity.ok(result);
    }
}
