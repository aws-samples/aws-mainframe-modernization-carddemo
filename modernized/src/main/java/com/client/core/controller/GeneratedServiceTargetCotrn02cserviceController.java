package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCotrn02cserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrn02cserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrn02cserviceService;
import com.client.core.service.GeneratedServiceTargetCotrn02cserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCotrn02cserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COTRN02CSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cotrn02cservice")
@Tag(name = "GeneratedServiceTargetCotrn02cserviceController", description = "REST API Controller for generated_service:TARGET_COTRN02CSERVICE")
public class GeneratedServiceTargetCotrn02cserviceController {

    private final GeneratedServiceTargetCotrn02cserviceService service;

    public GeneratedServiceTargetCotrn02cserviceController(GeneratedServiceTargetCotrn02cserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCotrn02cserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcotrn02cservice001")
    @Operation(summary = "Execute generated_service:TARGET_COTRN02CSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCotrn02cserviceService#executeGeneratedServiceTargetCotrn02cservice001 (Rule BR-GENERATED_SERVICE:TARGET_COTRN02CSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCotrn02cserviceResponse> handleGeneratedServiceTargetCotrn02cservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCotrn02cserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cotrn02cservice/generatedservicetargetcotrn02cservice001 invoked");
        GeneratedServiceTargetCotrn02cserviceResponse result = service.executeGeneratedServiceTargetCotrn02cservice001(request);
        return ResponseEntity.ok(result);
    }
}
