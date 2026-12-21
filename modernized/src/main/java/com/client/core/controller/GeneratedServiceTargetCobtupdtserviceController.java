package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCobtupdtserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCobtupdtserviceResponse;
import com.client.core.service.GeneratedServiceTargetCobtupdtserviceService;
import com.client.core.service.GeneratedServiceTargetCobtupdtserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCobtupdtserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COBTUPDTSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cobtupdtservice")
@Tag(name = "GeneratedServiceTargetCobtupdtserviceController", description = "REST API Controller for generated_service:TARGET_COBTUPDTSERVICE")
public class GeneratedServiceTargetCobtupdtserviceController {

    private final GeneratedServiceTargetCobtupdtserviceService service;

    public GeneratedServiceTargetCobtupdtserviceController(GeneratedServiceTargetCobtupdtserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCobtupdtserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcobtupdtservice001")
    @Operation(summary = "Execute generated_service:TARGET_COBTUPDTSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCobtupdtserviceService#executeGeneratedServiceTargetCobtupdtservice001 (Rule BR-GENERATED_SERVICE:TARGET_COBTUPDTSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCobtupdtserviceResponse> handleGeneratedServiceTargetCobtupdtservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCobtupdtserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cobtupdtservice/generatedservicetargetcobtupdtservice001 invoked");
        GeneratedServiceTargetCobtupdtserviceResponse result = service.executeGeneratedServiceTargetCobtupdtservice001(request);
        return ResponseEntity.ok(result);
    }
}
