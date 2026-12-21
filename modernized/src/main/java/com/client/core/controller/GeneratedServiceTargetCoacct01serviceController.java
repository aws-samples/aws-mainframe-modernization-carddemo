package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCoacct01serviceRequest;
import com.client.core.dto.GeneratedServiceTargetCoacct01serviceResponse;
import com.client.core.service.GeneratedServiceTargetCoacct01serviceService;
import com.client.core.service.GeneratedServiceTargetCoacct01serviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCoacct01serviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COACCT01SERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_coacct01service")
@Tag(name = "GeneratedServiceTargetCoacct01serviceController", description = "REST API Controller for generated_service:TARGET_COACCT01SERVICE")
public class GeneratedServiceTargetCoacct01serviceController {

    private final GeneratedServiceTargetCoacct01serviceService service;

    public GeneratedServiceTargetCoacct01serviceController(GeneratedServiceTargetCoacct01serviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCoacct01serviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcoacct01service001")
    @Operation(summary = "Execute generated_service:TARGET_COACCT01SERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCoacct01serviceService#executeGeneratedServiceTargetCoacct01service001 (Rule BR-GENERATED_SERVICE:TARGET_COACCT01SERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCoacct01serviceResponse> handleGeneratedServiceTargetCoacct01service001(@Valid @RequestBody(required = false) GeneratedServiceTargetCoacct01serviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_coacct01service/generatedservicetargetcoacct01service001 invoked");
        GeneratedServiceTargetCoacct01serviceResponse result = service.executeGeneratedServiceTargetCoacct01service001(request);
        return ResponseEntity.ok(result);
    }
}
