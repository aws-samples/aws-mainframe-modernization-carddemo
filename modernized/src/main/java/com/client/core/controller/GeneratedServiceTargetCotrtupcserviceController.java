package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCotrtupcserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrtupcserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrtupcserviceService;
import com.client.core.service.GeneratedServiceTargetCotrtupcserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCotrtupcserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COTRTUPCSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cotrtupcservice")
@Tag(name = "GeneratedServiceTargetCotrtupcserviceController", description = "REST API Controller for generated_service:TARGET_COTRTUPCSERVICE")
public class GeneratedServiceTargetCotrtupcserviceController {

    private final GeneratedServiceTargetCotrtupcserviceService service;

    public GeneratedServiceTargetCotrtupcserviceController(GeneratedServiceTargetCotrtupcserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCotrtupcserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcotrtupcservice001")
    @Operation(summary = "Execute generated_service:TARGET_COTRTUPCSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCotrtupcserviceService#executeGeneratedServiceTargetCotrtupcservice001 (Rule BR-GENERATED_SERVICE:TARGET_COTRTUPCSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCotrtupcserviceResponse> handleGeneratedServiceTargetCotrtupcservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCotrtupcserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cotrtupcservice/generatedservicetargetcotrtupcservice001 invoked");
        GeneratedServiceTargetCotrtupcserviceResponse result = service.executeGeneratedServiceTargetCotrtupcservice001(request);
        return ResponseEntity.ok(result);
    }
}
