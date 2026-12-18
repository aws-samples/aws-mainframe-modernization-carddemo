package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCoactupcserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCoactupcserviceResponse;
import com.client.core.service.GeneratedServiceTargetCoactupcserviceService;
import com.client.core.service.GeneratedServiceTargetCoactupcserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCoactupcserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COACTUPCSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_coactupcservice")
@Tag(name = "GeneratedServiceTargetCoactupcserviceController", description = "REST API Controller for generated_service:TARGET_COACTUPCSERVICE")
public class GeneratedServiceTargetCoactupcserviceController {

    private final GeneratedServiceTargetCoactupcserviceService service;

    public GeneratedServiceTargetCoactupcserviceController(GeneratedServiceTargetCoactupcserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCoactupcserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcoactupcservice001")
    @Operation(summary = "Execute generated_service:TARGET_COACTUPCSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCoactupcserviceService#executeGeneratedServiceTargetCoactupcservice001 (Rule BR-GENERATED_SERVICE:TARGET_COACTUPCSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCoactupcserviceResponse> handleGeneratedServiceTargetCoactupcservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCoactupcserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_coactupcservice/generatedservicetargetcoactupcservice001 invoked");
        GeneratedServiceTargetCoactupcserviceResponse result = service.executeGeneratedServiceTargetCoactupcservice001(request);
        return ResponseEntity.ok(result);
    }
}
