package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCopaua0cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCopaua0cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCopaua0cserviceService;
import com.client.core.service.GeneratedServiceTargetCopaua0cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCopaua0cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COPAUA0CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_copaua0cservice")
@Tag(name = "GeneratedServiceTargetCopaua0cserviceController", description = "REST API Controller for generated_service:TARGET_COPAUA0CSERVICE")
public class GeneratedServiceTargetCopaua0cserviceController {

    private final GeneratedServiceTargetCopaua0cserviceService service;

    public GeneratedServiceTargetCopaua0cserviceController(GeneratedServiceTargetCopaua0cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCopaua0cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcopaua0cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COPAUA0CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCopaua0cserviceService#executeGeneratedServiceTargetCopaua0cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COPAUA0CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCopaua0cserviceResponse> handleGeneratedServiceTargetCopaua0cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCopaua0cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_copaua0cservice/generatedservicetargetcopaua0cservice001 invoked");
        GeneratedServiceTargetCopaua0cserviceResponse result = service.executeGeneratedServiceTargetCopaua0cservice001(request);
        return ResponseEntity.ok(result);
    }
}
