package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrCotrtlic02Request;
import com.client.core.dto.RuleBrCotrtlic02Response;
import com.client.core.service.RuleBrCotrtlic02Service;
import com.client.core.service.RuleBrCotrtlic02Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrCotrtlic02Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_COTRTLIC_02
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_cotrtlic_02")
@Tag(name = "RuleBrCotrtlic02Controller", description = "REST API Controller for rule_BR_COTRTLIC_02")
public class RuleBrCotrtlic02Controller {

    private final RuleBrCotrtlic02Service service;

    public RuleBrCotrtlic02Controller(RuleBrCotrtlic02Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrCotrtlic02Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrcotrtlic02001")
    @Operation(summary = "Execute rule_BR_COTRTLIC_02 Transaction Processing", description = "Endpoint invoking RuleBrCotrtlic02Service#executeRuleBrCotrtlic02001 (Rule BR-RULE_BR_COTRTLIC_02-001)")
    public ResponseEntity<RuleBrCotrtlic02Response> handleRuleBrCotrtlic02001(@Valid @RequestBody(required = false) RuleBrCotrtlic02Request request) {
        log.info("REST POST /api/v1/core/rule_br_cotrtlic_02/rulebrcotrtlic02001 invoked");
        RuleBrCotrtlic02Response result = service.executeRuleBrCotrtlic02001(request);
        return ResponseEntity.ok(result);
    }
}
