package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetComen01cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetComen01cserviceResponse;
import com.client.core.service.GeneratedServiceTargetComen01cserviceService;
import com.client.core.service.GeneratedServiceTargetComen01cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetComen01cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COMEN01CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_comen01cservice")
@Tag(name = "GeneratedServiceTargetComen01cserviceController", description = "REST API Controller for generated_service:TARGET_COMEN01CSERVICE")
public class GeneratedServiceTargetComen01cserviceController {

    private final GeneratedServiceTargetComen01cserviceService service;

    public GeneratedServiceTargetComen01cserviceController(GeneratedServiceTargetComen01cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetComen01cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcomen01cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COMEN01CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetComen01cserviceService#executeGeneratedServiceTargetComen01cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COMEN01CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetComen01cserviceResponse> handleGeneratedServiceTargetComen01cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetComen01cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_comen01cservice/generatedservicetargetcomen01cservice001 invoked");
        GeneratedServiceTargetComen01cserviceResponse result = service.executeGeneratedServiceTargetComen01cservice001(request);
        return ResponseEntity.ok(result);
    }
}
