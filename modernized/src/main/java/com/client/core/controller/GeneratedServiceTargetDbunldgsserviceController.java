package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetDbunldgsserviceRequest;
import com.client.core.dto.GeneratedServiceTargetDbunldgsserviceResponse;
import com.client.core.service.GeneratedServiceTargetDbunldgsserviceService;
import com.client.core.service.GeneratedServiceTargetDbunldgsserviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetDbunldgsserviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_DBUNLDGSSERVICE
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_dbunldgsservice")
@Tag(name = "GeneratedServiceTargetDbunldgsserviceController", description = "REST API Controller for generated_service:TARGET_DBUNLDGSSERVICE")
public class GeneratedServiceTargetDbunldgsserviceController {

    private final GeneratedServiceTargetDbunldgsserviceService service;

    public GeneratedServiceTargetDbunldgsserviceController(GeneratedServiceTargetDbunldgsserviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetDbunldgsserviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetdbunldgsservice001")
    @Operation(summary = "Execute generated_service:TARGET_DBUNLDGSSERVICE Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetDbunldgsserviceService#executeGeneratedServiceTargetDbunldgsservice001 (Rule BR-GENERATED_SERVICE:TARGET_DBUNLDGSSERVICE-001)")
    public ResponseEntity<GeneratedServiceTargetDbunldgsserviceResponse> handleGeneratedServiceTargetDbunldgsservice001(@Valid @RequestBody(required = false) GeneratedServiceTargetDbunldgsserviceRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_dbunldgsservice/generatedservicetargetdbunldgsservice001 invoked");
        GeneratedServiceTargetDbunldgsserviceResponse result = service.executeGeneratedServiceTargetDbunldgsservice001(request);
        return ResponseEntity.ok(result);
    }
}
