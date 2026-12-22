package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCotrn01cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrn01cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrn01cserviceService;
import com.client.core.service.GeneratedServiceTargetCotrn01cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCotrn01cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COTRN01CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cotrn01cservice")
@Tag(name = "GeneratedServiceTargetCotrn01cserviceController", description = "REST API Controller for generated_service:TARGET_COTRN01CSERVICE")
public class GeneratedServiceTargetCotrn01cserviceController {

    private final GeneratedServiceTargetCotrn01cserviceService service;

    public GeneratedServiceTargetCotrn01cserviceController(GeneratedServiceTargetCotrn01cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCotrn01cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcotrn01cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COTRN01CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCotrn01cserviceService#executeGeneratedServiceTargetCotrn01cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COTRN01CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCotrn01cserviceResponse> handleGeneratedServiceTargetCotrn01cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCotrn01cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cotrn01cservice/generatedservicetargetcotrn01cservice001 invoked");
        GeneratedServiceTargetCotrn01cserviceResponse result = service.executeGeneratedServiceTargetCotrn01cservice001(request);
        return ResponseEntity.ok(result);
    }
}
