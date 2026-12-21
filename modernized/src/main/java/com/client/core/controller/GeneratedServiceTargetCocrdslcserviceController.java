package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCocrdslcserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCocrdslcserviceResponse;
import com.client.core.service.GeneratedServiceTargetCocrdslcserviceService;
import com.client.core.service.GeneratedServiceTargetCocrdslcserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCocrdslcserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COCRDSLCSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cocrdslcservice")
@Tag(name = "GeneratedServiceTargetCocrdslcserviceController", description = "REST API Controller for generated_service:TARGET_COCRDSLCSERVICE")
public class GeneratedServiceTargetCocrdslcserviceController {

    private final GeneratedServiceTargetCocrdslcserviceService service;

    public GeneratedServiceTargetCocrdslcserviceController(GeneratedServiceTargetCocrdslcserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCocrdslcserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcocrdslcservice001")
    @Operation(summary = "Execute generated_service:TARGET_COCRDSLCSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCocrdslcserviceService#executeGeneratedServiceTargetCocrdslcservice001 (Rule BR-GENERATED_SERVICE:TARGET_COCRDSLCSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCocrdslcserviceResponse> handleGeneratedServiceTargetCocrdslcservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCocrdslcserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cocrdslcservice/generatedservicetargetcocrdslcservice001 invoked");
        GeneratedServiceTargetCocrdslcserviceResponse result = service.executeGeneratedServiceTargetCocrdslcservice001(request);
        return ResponseEntity.ok(result);
    }
}
