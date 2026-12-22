package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCobil00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCobil00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCobil00cserviceService;
import com.client.core.service.GeneratedServiceTargetCobil00cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCobil00cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COBIL00CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cobil00cservice")
@Tag(name = "GeneratedServiceTargetCobil00cserviceController", description = "REST API Controller for generated_service:TARGET_COBIL00CSERVICE")
public class GeneratedServiceTargetCobil00cserviceController {

    private final GeneratedServiceTargetCobil00cserviceService service;

    public GeneratedServiceTargetCobil00cserviceController(GeneratedServiceTargetCobil00cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCobil00cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcobil00cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COBIL00CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCobil00cserviceService#executeGeneratedServiceTargetCobil00cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COBIL00CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCobil00cserviceResponse> handleGeneratedServiceTargetCobil00cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCobil00cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cobil00cservice/generatedservicetargetcobil00cservice001 invoked");
        GeneratedServiceTargetCobil00cserviceResponse result = service.executeGeneratedServiceTargetCobil00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
