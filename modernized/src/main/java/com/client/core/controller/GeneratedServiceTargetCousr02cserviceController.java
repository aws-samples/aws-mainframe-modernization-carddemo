package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCousr02cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCousr02cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCousr02cserviceService;
import com.client.core.service.GeneratedServiceTargetCousr02cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCousr02cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COUSR02CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cousr02cservice")
@Tag(name = "GeneratedServiceTargetCousr02cserviceController", description = "REST API Controller for generated_service:TARGET_COUSR02CSERVICE")
public class GeneratedServiceTargetCousr02cserviceController {

    private final GeneratedServiceTargetCousr02cserviceService service;

    public GeneratedServiceTargetCousr02cserviceController(GeneratedServiceTargetCousr02cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCousr02cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcousr02cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COUSR02CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCousr02cserviceService#executeGeneratedServiceTargetCousr02cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COUSR02CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCousr02cserviceResponse> handleGeneratedServiceTargetCousr02cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCousr02cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cousr02cservice/generatedservicetargetcousr02cservice001 invoked");
        GeneratedServiceTargetCousr02cserviceResponse result = service.executeGeneratedServiceTargetCousr02cservice001(request);
        return ResponseEntity.ok(result);
    }
}
