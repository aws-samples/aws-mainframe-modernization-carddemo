package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCodate01serviceRequest;
import com.client.core.dto.GeneratedServiceTargetCodate01serviceResponse;
import com.client.core.service.GeneratedServiceTargetCodate01serviceService;
import com.client.core.service.GeneratedServiceTargetCodate01serviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCodate01serviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_CODATE01SERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_codate01service")
@Tag(name = "GeneratedServiceTargetCodate01serviceController", description = "REST API Controller for generated_service:TARGET_CODATE01SERVICE")
public class GeneratedServiceTargetCodate01serviceController {

    private final GeneratedServiceTargetCodate01serviceService service;

    public GeneratedServiceTargetCodate01serviceController(GeneratedServiceTargetCodate01serviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCodate01serviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcodate01service001")
    @Operation(summary = "Execute generated_service:TARGET_CODATE01SERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCodate01serviceService#executeGeneratedServiceTargetCodate01service001 (Rule BR-GENERATED_SERVICE:TARGET_CODATE01SERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCodate01serviceResponse> handleGeneratedServiceTargetCodate01service001(@Valid @RequestBody(required = false) GeneratedServiceTargetCodate01serviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_codate01service/generatedservicetargetcodate01service001 invoked");
        GeneratedServiceTargetCodate01serviceResponse result = service.executeGeneratedServiceTargetCodate01service001(request);
        return ResponseEntity.ok(result);
    }
}
