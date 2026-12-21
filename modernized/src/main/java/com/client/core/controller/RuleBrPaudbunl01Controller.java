package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrPaudbunl01Request;
import com.client.core.dto.RuleBrPaudbunl01Response;
import com.client.core.service.RuleBrPaudbunl01Service;
import com.client.core.service.RuleBrPaudbunl01Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrPaudbunl01Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_PAUDBUNL_01
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_paudbunl_01")
@Tag(name = "RuleBrPaudbunl01Controller", description = "REST API Controller for rule_BR_PAUDBUNL_01")
public class RuleBrPaudbunl01Controller {

    private final RuleBrPaudbunl01Service service;

    public RuleBrPaudbunl01Controller(RuleBrPaudbunl01Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrPaudbunl01Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrpaudbunl01001")
    @Operation(summary = "Execute rule_BR_PAUDBUNL_01 Transaction Processing", description = "Endpoint invoking RuleBrPaudbunl01Service#executeRuleBrPaudbunl01001 (Rule BR-RULE_BR_PAUDBUNL_01-001)")
    public ResponseEntity<RuleBrPaudbunl01Response> handleRuleBrPaudbunl01001(@Valid @RequestBody(required = false) RuleBrPaudbunl01Request request) {
        log.info("REST POST /api/v1/core/rule_br_paudbunl_01/rulebrpaudbunl01001 invoked");
        RuleBrPaudbunl01Response result = service.executeRuleBrPaudbunl01001(request);
        return ResponseEntity.ok(result);
    }
}
