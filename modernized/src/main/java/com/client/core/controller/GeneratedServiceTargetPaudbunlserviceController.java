package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetPaudbunlserviceRequest;
import com.client.core.dto.GeneratedServiceTargetPaudbunlserviceResponse;
import com.client.core.service.GeneratedServiceTargetPaudbunlserviceService;
import com.client.core.service.GeneratedServiceTargetPaudbunlserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetPaudbunlserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_PAUDBUNLSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_paudbunlservice")
@Tag(name = "GeneratedServiceTargetPaudbunlserviceController", description = "REST API Controller for generated_service:TARGET_PAUDBUNLSERVICE")
public class GeneratedServiceTargetPaudbunlserviceController {

    private final GeneratedServiceTargetPaudbunlserviceService service;

    public GeneratedServiceTargetPaudbunlserviceController(GeneratedServiceTargetPaudbunlserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetPaudbunlserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetpaudbunlservice001")
    @Operation(summary = "Execute generated_service:TARGET_PAUDBUNLSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetPaudbunlserviceService#executeGeneratedServiceTargetPaudbunlservice001 (Rule BR-GENERATED_SERVICE:TARGET_PAUDBUNLSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetPaudbunlserviceResponse> handleGeneratedServiceTargetPaudbunlservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetPaudbunlserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_paudbunlservice/generatedservicetargetpaudbunlservice001 invoked");
        GeneratedServiceTargetPaudbunlserviceResponse result = service.executeGeneratedServiceTargetPaudbunlservice001(request);
        return ResponseEntity.ok(result);
    }
}
