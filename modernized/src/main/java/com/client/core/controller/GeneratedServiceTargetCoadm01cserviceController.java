package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCoadm01cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCoadm01cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCoadm01cserviceService;
import com.client.core.service.GeneratedServiceTargetCoadm01cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCoadm01cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COADM01CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_coadm01cservice")
@Tag(name = "GeneratedServiceTargetCoadm01cserviceController", description = "REST API Controller for generated_service:TARGET_COADM01CSERVICE")
public class GeneratedServiceTargetCoadm01cserviceController {

    private final GeneratedServiceTargetCoadm01cserviceService service;

    public GeneratedServiceTargetCoadm01cserviceController(GeneratedServiceTargetCoadm01cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCoadm01cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcoadm01cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COADM01CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCoadm01cserviceService#executeGeneratedServiceTargetCoadm01cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COADM01CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCoadm01cserviceResponse> handleGeneratedServiceTargetCoadm01cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCoadm01cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_coadm01cservice/generatedservicetargetcoadm01cservice001 invoked");
        GeneratedServiceTargetCoadm01cserviceResponse result = service.executeGeneratedServiceTargetCoadm01cservice001(request);
        return ResponseEntity.ok(result);
    }
}
