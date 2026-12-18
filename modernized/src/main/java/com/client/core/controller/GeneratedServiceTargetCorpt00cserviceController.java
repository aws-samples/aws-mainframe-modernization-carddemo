package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCorpt00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCorpt00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCorpt00cserviceService;
import com.client.core.service.GeneratedServiceTargetCorpt00cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCorpt00cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_CORPT00CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_corpt00cservice")
@Tag(name = "GeneratedServiceTargetCorpt00cserviceController", description = "REST API Controller for generated_service:TARGET_CORPT00CSERVICE")
public class GeneratedServiceTargetCorpt00cserviceController {

    private final GeneratedServiceTargetCorpt00cserviceService service;

    public GeneratedServiceTargetCorpt00cserviceController(GeneratedServiceTargetCorpt00cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCorpt00cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcorpt00cservice001")
    @Operation(summary = "Execute generated_service:TARGET_CORPT00CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCorpt00cserviceService#executeGeneratedServiceTargetCorpt00cservice001 (Rule BR-GENERATED_SERVICE:TARGET_CORPT00CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCorpt00cserviceResponse> handleGeneratedServiceTargetCorpt00cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCorpt00cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_corpt00cservice/generatedservicetargetcorpt00cservice001 invoked");
        GeneratedServiceTargetCorpt00cserviceResponse result = service.executeGeneratedServiceTargetCorpt00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
