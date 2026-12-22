package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCocrdupcserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCocrdupcserviceResponse;
import com.client.core.service.GeneratedServiceTargetCocrdupcserviceService;
import com.client.core.service.GeneratedServiceTargetCocrdupcserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCocrdupcserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COCRDUPCSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cocrdupcservice")
@Tag(name = "GeneratedServiceTargetCocrdupcserviceController", description = "REST API Controller for generated_service:TARGET_COCRDUPCSERVICE")
public class GeneratedServiceTargetCocrdupcserviceController {

    private final GeneratedServiceTargetCocrdupcserviceService service;

    public GeneratedServiceTargetCocrdupcserviceController(GeneratedServiceTargetCocrdupcserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCocrdupcserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcocrdupcservice001")
    @Operation(summary = "Execute generated_service:TARGET_COCRDUPCSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCocrdupcserviceService#executeGeneratedServiceTargetCocrdupcservice001 (Rule BR-GENERATED_SERVICE:TARGET_COCRDUPCSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCocrdupcserviceResponse> handleGeneratedServiceTargetCocrdupcservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCocrdupcserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cocrdupcservice/generatedservicetargetcocrdupcservice001 invoked");
        GeneratedServiceTargetCocrdupcserviceResponse result = service.executeGeneratedServiceTargetCocrdupcservice001(request);
        return ResponseEntity.ok(result);
    }
}
