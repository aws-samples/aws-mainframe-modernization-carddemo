package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCousr01cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCousr01cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCousr01cserviceService;
import com.client.core.service.GeneratedServiceTargetCousr01cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCousr01cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COUSR01CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cousr01cservice")
@Tag(name = "GeneratedServiceTargetCousr01cserviceController", description = "REST API Controller for generated_service:TARGET_COUSR01CSERVICE")
public class GeneratedServiceTargetCousr01cserviceController {

    private final GeneratedServiceTargetCousr01cserviceService service;

    public GeneratedServiceTargetCousr01cserviceController(GeneratedServiceTargetCousr01cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCousr01cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcousr01cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COUSR01CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCousr01cserviceService#executeGeneratedServiceTargetCousr01cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COUSR01CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCousr01cserviceResponse> handleGeneratedServiceTargetCousr01cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCousr01cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cousr01cservice/generatedservicetargetcousr01cservice001 invoked");
        GeneratedServiceTargetCousr01cserviceResponse result = service.executeGeneratedServiceTargetCousr01cservice001(request);
        return ResponseEntity.ok(result);
    }
}
