package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCousr00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCousr00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCousr00cserviceService;
import com.client.core.service.GeneratedServiceTargetCousr00cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCousr00cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COUSR00CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cousr00cservice")
@Tag(name = "GeneratedServiceTargetCousr00cserviceController", description = "REST API Controller for generated_service:TARGET_COUSR00CSERVICE")
public class GeneratedServiceTargetCousr00cserviceController {

    private final GeneratedServiceTargetCousr00cserviceService service;

    public GeneratedServiceTargetCousr00cserviceController(GeneratedServiceTargetCousr00cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCousr00cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcousr00cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COUSR00CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCousr00cserviceService#executeGeneratedServiceTargetCousr00cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COUSR00CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCousr00cserviceResponse> handleGeneratedServiceTargetCousr00cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCousr00cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cousr00cservice/generatedservicetargetcousr00cservice001 invoked");
        GeneratedServiceTargetCousr00cserviceResponse result = service.executeGeneratedServiceTargetCousr00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
