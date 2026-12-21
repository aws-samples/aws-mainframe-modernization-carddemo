package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCopaus0cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCopaus0cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCopaus0cserviceService;
import com.client.core.service.GeneratedServiceTargetCopaus0cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCopaus0cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COPAUS0CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_copaus0cservice")
@Tag(name = "GeneratedServiceTargetCopaus0cserviceController", description = "REST API Controller for generated_service:TARGET_COPAUS0CSERVICE")
public class GeneratedServiceTargetCopaus0cserviceController {

    private final GeneratedServiceTargetCopaus0cserviceService service;

    public GeneratedServiceTargetCopaus0cserviceController(GeneratedServiceTargetCopaus0cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCopaus0cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcopaus0cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COPAUS0CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCopaus0cserviceService#executeGeneratedServiceTargetCopaus0cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COPAUS0CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCopaus0cserviceResponse> handleGeneratedServiceTargetCopaus0cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCopaus0cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_copaus0cservice/generatedservicetargetcopaus0cservice001 invoked");
        GeneratedServiceTargetCopaus0cserviceResponse result = service.executeGeneratedServiceTargetCopaus0cservice001(request);
        return ResponseEntity.ok(result);
    }
}
