package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.GeneratedServiceTargetCbtrn03cbatchjobconfigRequest;
import com.client.core.dto.GeneratedServiceTargetCbtrn03cbatchjobconfigResponse;
import com.client.core.service.GeneratedServiceTargetCbtrn03cbatchjobconfigService;
import com.client.core.service.GeneratedServiceTargetCbtrn03cbatchjobconfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: GeneratedServiceTargetCbtrn03cbatchjobconfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: generated_service:TARGET_CBTRN03CBATCHJOBCONFIG
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/generated_service_target_cbtrn03cbatchjobconfig")
@Tag(name = "GeneratedServiceTargetCbtrn03cbatchjobconfigController", description = "REST API Controller for generated_service:TARGET_CBTRN03CBATCHJOBCONFIG")
public class GeneratedServiceTargetCbtrn03cbatchjobconfigController {

    private final GeneratedServiceTargetCbtrn03cbatchjobconfigService service;

    public GeneratedServiceTargetCbtrn03cbatchjobconfigController(GeneratedServiceTargetCbtrn03cbatchjobconfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies GeneratedServiceTargetCbtrn03cbatchjobconfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/generatedservicetargetcbtrn03cbatchjobconfig001")
    @Operation(summary = "Execute generated_service:TARGET_CBTRN03CBATCHJOBCONFIG Transaction Processing", description = "Endpoint invoking GeneratedServiceTargetCbtrn03cbatchjobconfigService#executeGeneratedServiceTargetCbtrn03cbatchjobconfig001 (Rule BR-GENERATED_SERVICE:TARGET_CBTRN03CBATCHJOBCONFIG-001)")
    public ResponseEntity<GeneratedServiceTargetCbtrn03cbatchjobconfigResponse> handleGeneratedServiceTargetCbtrn03cbatchjobconfig001(@Valid @RequestBody(required = false) GeneratedServiceTargetCbtrn03cbatchjobconfigRequest request) {
        log.info("REST POST /api/v1/core/generated_service_target_cbtrn03cbatchjobconfig/generatedservicetargetcbtrn03cbatchjobconfig001 invoked");
        GeneratedServiceTargetCbtrn03cbatchjobconfigResponse result = service.executeGeneratedServiceTargetCbtrn03cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
