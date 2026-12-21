package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCotrn00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrn00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrn00cserviceService;
import com.client.core.service.GeneratedServiceTargetCotrn00cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCotrn00cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COTRN00CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cotrn00cservice")
@Tag(name = "GeneratedServiceTargetCotrn00cserviceController", description = "REST API Controller for generated_service:TARGET_COTRN00CSERVICE")
public class GeneratedServiceTargetCotrn00cserviceController {

    private final GeneratedServiceTargetCotrn00cserviceService service;

    public GeneratedServiceTargetCotrn00cserviceController(GeneratedServiceTargetCotrn00cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCotrn00cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcotrn00cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COTRN00CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCotrn00cserviceService#executeGeneratedServiceTargetCotrn00cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COTRN00CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCotrn00cserviceResponse> handleGeneratedServiceTargetCotrn00cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCotrn00cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cotrn00cservice/generatedservicetargetcotrn00cservice001 invoked");
        GeneratedServiceTargetCotrn00cserviceResponse result = service.executeGeneratedServiceTargetCotrn00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
