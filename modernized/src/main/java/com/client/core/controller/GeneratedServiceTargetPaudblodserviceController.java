package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetPaudblodserviceRequest;
import com.client.core.dto.GeneratedServiceTargetPaudblodserviceResponse;
import com.client.core.service.GeneratedServiceTargetPaudblodserviceService;
import com.client.core.service.GeneratedServiceTargetPaudblodserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetPaudblodserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_PAUDBLODSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_paudblodservice")
@Tag(name = "GeneratedServiceTargetPaudblodserviceController", description = "REST API Controller for generated_service:TARGET_PAUDBLODSERVICE")
public class GeneratedServiceTargetPaudblodserviceController {

    private final GeneratedServiceTargetPaudblodserviceService service;

    public GeneratedServiceTargetPaudblodserviceController(GeneratedServiceTargetPaudblodserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetPaudblodserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetpaudblodservice001")
    @Operation(summary = "Execute generated_service:TARGET_PAUDBLODSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetPaudblodserviceService#executeGeneratedServiceTargetPaudblodservice001 (Rule BR-GENERATED_SERVICE:TARGET_PAUDBLODSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetPaudblodserviceResponse> handleGeneratedServiceTargetPaudblodservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetPaudblodserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_paudblodservice/generatedservicetargetpaudblodservice001 invoked");
        GeneratedServiceTargetPaudblodserviceResponse result = service.executeGeneratedServiceTargetPaudblodservice001(request);
        return ResponseEntity.ok(result);
    }
}
