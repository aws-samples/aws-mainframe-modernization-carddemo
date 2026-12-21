package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCousr03cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCousr03cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCousr03cserviceService;
import com.client.core.service.GeneratedServiceTargetCousr03cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCousr03cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COUSR03CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cousr03cservice")
@Tag(name = "GeneratedServiceTargetCousr03cserviceController", description = "REST API Controller for generated_service:TARGET_COUSR03CSERVICE")
public class GeneratedServiceTargetCousr03cserviceController {

    private final GeneratedServiceTargetCousr03cserviceService service;

    public GeneratedServiceTargetCousr03cserviceController(GeneratedServiceTargetCousr03cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCousr03cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcousr03cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COUSR03CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCousr03cserviceService#executeGeneratedServiceTargetCousr03cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COUSR03CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCousr03cserviceResponse> handleGeneratedServiceTargetCousr03cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCousr03cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cousr03cservice/generatedservicetargetcousr03cservice001 invoked");
        GeneratedServiceTargetCousr03cserviceResponse result = service.executeGeneratedServiceTargetCousr03cservice001(request);
        return ResponseEntity.ok(result);
    }
}
