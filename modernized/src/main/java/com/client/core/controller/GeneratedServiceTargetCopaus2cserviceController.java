package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCopaus2cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCopaus2cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCopaus2cserviceService;
import com.client.core.service.GeneratedServiceTargetCopaus2cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCopaus2cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COPAUS2CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_copaus2cservice")
@Tag(name = "GeneratedServiceTargetCopaus2cserviceController", description = "REST API Controller for generated_service:TARGET_COPAUS2CSERVICE")
public class GeneratedServiceTargetCopaus2cserviceController {

    private final GeneratedServiceTargetCopaus2cserviceService service;

    public GeneratedServiceTargetCopaus2cserviceController(GeneratedServiceTargetCopaus2cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCopaus2cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcopaus2cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COPAUS2CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCopaus2cserviceService#executeGeneratedServiceTargetCopaus2cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COPAUS2CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCopaus2cserviceResponse> handleGeneratedServiceTargetCopaus2cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCopaus2cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_copaus2cservice/generatedservicetargetcopaus2cservice001 invoked");
        GeneratedServiceTargetCopaus2cserviceResponse result = service.executeGeneratedServiceTargetCopaus2cservice001(request);
        return ResponseEntity.ok(result);
    }
}
