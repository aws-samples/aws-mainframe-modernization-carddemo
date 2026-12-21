package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.RuleBrCotrtlic01Request;
import com.client.core.dto.RuleBrCotrtlic01Response;
import com.client.core.service.RuleBrCotrtlic01Service;
import com.client.core.service.RuleBrCotrtlic01Service.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: RuleBrCotrtlic01Controller
 *
 * RESTful HTTP boundary for modernized COBOL module: rule_BR_COTRTLIC_01
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/rule_br_cotrtlic_01")
@Tag(name = "RuleBrCotrtlic01Controller", description = "REST API Controller for rule_BR_COTRTLIC_01")
public class RuleBrCotrtlic01Controller {

    private final RuleBrCotrtlic01Service service;

    public RuleBrCotrtlic01Controller(RuleBrCotrtlic01Service service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies RuleBrCotrtlic01Service status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/rulebrcotrtlic01001")
    @Operation(summary = "Execute rule_BR_COTRTLIC_01 Transaction Processing", description = "Endpoint invoking RuleBrCotrtlic01Service#executeRuleBrCotrtlic01001 (Rule BR-RULE_BR_COTRTLIC_01-001)")
    public ResponseEntity<RuleBrCotrtlic01Response> handleRuleBrCotrtlic01001(@Valid @RequestBody(required = false) RuleBrCotrtlic01Request request) {
        log.info("REST POST /api/v1/core/rule_br_cotrtlic_01/rulebrcotrtlic01001 invoked");
        RuleBrCotrtlic01Response result = service.executeRuleBrCotrtlic01001(request);
        return ResponseEntity.ok(result);
    }
}
