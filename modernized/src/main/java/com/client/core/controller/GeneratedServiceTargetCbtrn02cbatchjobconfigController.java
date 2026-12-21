package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCbtrn02cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbtrn02cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbtrn02cbatchjobconfigService;
import com.client.core.service.GeneratedServiceTargetCbtrn02cbatchjobconfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCbtrn02cbatchjobconfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_CBTRN02CBATCHJOBCONFIG
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cbtrn02cbatchjobconfig")
@Tag(name = "GeneratedServiceTargetCbtrn02cbatchjobconfigController", description = "REST API Controller for generated_service:TARGET_CBTRN02CBATCHJOBCONFIG")
public class GeneratedServiceTargetCbtrn02cbatchjobconfigController {

    private final GeneratedServiceTargetCbtrn02cbatchjobconfigService service;

    public GeneratedServiceTargetCbtrn02cbatchjobconfigController(GeneratedServiceTargetCbtrn02cbatchjobconfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCbtrn02cbatchjobconfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcbtrn02cbatchjobconfig001")
    @Operation(summary = "Execute generated_service:TARGET_CBTRN02CBATCHJOBCONFIG Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCbtrn02cbatchjobconfigService#executeGeneratedServiceTargetCbtrn02cbatchjobconfig001 (Rule BR-GENERATED_SERVICE:TARGET_CBTRN02CBATCHJOBCONFIG-001)")
    public ResponseEntity<GeneratedServiceTargetCbtrn02cbatchjobconfigResponse> handleGeneratedServiceTargetCbtrn02cbatchjobconfig001(@Valid @RequestBody(required = false) GeneratedServiceTargetCbtrn02cbatchjobconfigRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cbtrn02cbatchjobconfig/generatedservicetargetcbtrn02cbatchjobconfig001 invoked");
        GeneratedServiceTargetCbtrn02cbatchjobconfigResponse result = service.executeGeneratedServiceTargetCbtrn02cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
