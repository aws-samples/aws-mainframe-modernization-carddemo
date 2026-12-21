package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCsutldtcserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCsutldtcserviceResponse;
import com.client.core.service.GeneratedServiceTargetCsutldtcserviceService;
import com.client.core.service.GeneratedServiceTargetCsutldtcserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCsutldtcserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_CSUTLDTCSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_csutldtcservice")
@Tag(name = "GeneratedServiceTargetCsutldtcserviceController", description = "REST API Controller for generated_service:TARGET_CSUTLDTCSERVICE")
public class GeneratedServiceTargetCsutldtcserviceController {

    private final GeneratedServiceTargetCsutldtcserviceService service;

    public GeneratedServiceTargetCsutldtcserviceController(GeneratedServiceTargetCsutldtcserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCsutldtcserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcsutldtcservice001")
    @Operation(summary = "Execute generated_service:TARGET_CSUTLDTCSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCsutldtcserviceService#executeGeneratedServiceTargetCsutldtcservice001 (Rule BR-GENERATED_SERVICE:TARGET_CSUTLDTCSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCsutldtcserviceResponse> handleGeneratedServiceTargetCsutldtcservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCsutldtcserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_csutldtcservice/generatedservicetargetcsutldtcservice001 invoked");
        GeneratedServiceTargetCsutldtcserviceResponse result = service.executeGeneratedServiceTargetCsutldtcservice001(request);
        return ResponseEntity.ok(result);
    }
}
