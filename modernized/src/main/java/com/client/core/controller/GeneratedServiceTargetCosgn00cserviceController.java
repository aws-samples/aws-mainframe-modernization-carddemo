package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCosgn00cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCosgn00cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCosgn00cserviceService;
import com.client.core.service.GeneratedServiceTargetCosgn00cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCosgn00cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COSGN00CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cosgn00cservice")
@Tag(name = "GeneratedServiceTargetCosgn00cserviceController", description = "REST API Controller for generated_service:TARGET_COSGN00CSERVICE")
public class GeneratedServiceTargetCosgn00cserviceController {

    private final GeneratedServiceTargetCosgn00cserviceService service;

    public GeneratedServiceTargetCosgn00cserviceController(GeneratedServiceTargetCosgn00cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCosgn00cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcosgn00cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COSGN00CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCosgn00cserviceService#executeGeneratedServiceTargetCosgn00cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COSGN00CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCosgn00cserviceResponse> handleGeneratedServiceTargetCosgn00cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCosgn00cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cosgn00cservice/generatedservicetargetcosgn00cservice001 invoked");
        GeneratedServiceTargetCosgn00cserviceResponse result = service.executeGeneratedServiceTargetCosgn00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
