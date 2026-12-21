package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCotrtlicserviceRequest;
import com.client.core.dto.GeneratedServiceTargetCotrtlicserviceResponse;
import com.client.core.service.GeneratedServiceTargetCotrtlicserviceService;
import com.client.core.service.GeneratedServiceTargetCotrtlicserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCotrtlicserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_COTRTLICSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cotrtlicservice")
@Tag(name = "GeneratedServiceTargetCotrtlicserviceController", description = "REST API Controller for generated_service:TARGET_COTRTLICSERVICE")
public class GeneratedServiceTargetCotrtlicserviceController {

    private final GeneratedServiceTargetCotrtlicserviceService service;

    public GeneratedServiceTargetCotrtlicserviceController(GeneratedServiceTargetCotrtlicserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCotrtlicserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcotrtlicservice001")
    @Operation(summary = "Execute generated_service:TARGET_COTRTLICSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCotrtlicserviceService#executeGeneratedServiceTargetCotrtlicservice001 (Rule BR-GENERATED_SERVICE:TARGET_COTRTLICSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetCotrtlicserviceResponse> handleGeneratedServiceTargetCotrtlicservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetCotrtlicserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cotrtlicservice/generatedservicetargetcotrtlicservice001 invoked");
        GeneratedServiceTargetCotrtlicserviceResponse result = service.executeGeneratedServiceTargetCotrtlicservice001(request);
        return ResponseEntity.ok(result);
    }
}
