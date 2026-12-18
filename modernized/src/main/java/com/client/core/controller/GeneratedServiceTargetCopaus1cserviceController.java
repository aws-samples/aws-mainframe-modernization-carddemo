package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCopaus1cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCopaus1cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCopaus1cserviceService;
import com.client.core.service.GeneratedServiceTargetCopaus1cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCopaus1cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COPAUS1CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_copaus1cservice")
@Tag(name = "GeneratedServiceTargetCopaus1cserviceController", description = "REST API Controller for generated_service:TARGET_COPAUS1CSERVICE")
public class GeneratedServiceTargetCopaus1cserviceController {

    private final GeneratedServiceTargetCopaus1cserviceService service;

    public GeneratedServiceTargetCopaus1cserviceController(GeneratedServiceTargetCopaus1cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCopaus1cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcopaus1cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COPAUS1CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCopaus1cserviceService#executeGeneratedServiceTargetCopaus1cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COPAUS1CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCopaus1cserviceResponse> handleGeneratedServiceTargetCopaus1cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCopaus1cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_copaus1cservice/generatedservicetargetcopaus1cservice001 invoked");
        GeneratedServiceTargetCopaus1cserviceResponse result = service.executeGeneratedServiceTargetCopaus1cservice001(request);
        return ResponseEntity.ok(result);
    }
}
