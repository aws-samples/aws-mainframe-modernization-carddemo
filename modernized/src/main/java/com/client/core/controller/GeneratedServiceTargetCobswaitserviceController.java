package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCobswaitserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCobswaitserviceResponse;
import com.client.core.service.GeneratedServiceTargetCobswaitserviceService;
import com.client.core.service.GeneratedServiceTargetCobswaitserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCobswaitserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COBSWAITSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cobswaitservice")
@Tag(name = "GeneratedServiceTargetCobswaitserviceController", description = "REST API Controller for generated_service:TARGET_COBSWAITSERVICE")
public class GeneratedServiceTargetCobswaitserviceController {

    private final GeneratedServiceTargetCobswaitserviceService service;

    public GeneratedServiceTargetCobswaitserviceController(GeneratedServiceTargetCobswaitserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCobswaitserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcobswaitservice001")
    @Operation(summary = "Execute generated_service:TARGET_COBSWAITSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCobswaitserviceService#executeGeneratedServiceTargetCobswaitservice001 (Rule BR-GENERATED_SERVICE:TARGET_COBSWAITSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCobswaitserviceResponse> handleGeneratedServiceTargetCobswaitservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCobswaitserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cobswaitservice/generatedservicetargetcobswaitservice001 invoked");
        GeneratedServiceTargetCobswaitserviceResponse result = service.executeGeneratedServiceTargetCobswaitservice001(request);
        return ResponseEntity.ok(result);
    }
}
