package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbexportBatchJobConfigRequest;
import com.client.core.dto.TargetCbexportBatchJobConfigResponse;
import com.client.core.service.TargetCbexportBatchJobConfigService;
import com.client.core.service.TargetCbexportBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbexportBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CbexportBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbexportbatchjobconfig")
@Tag(name = "TargetCbexportBatchJobConfigController", description = "REST API Controller for target_CbexportBatchJobConfig")
public class TargetCbexportBatchJobConfigController {

    private final TargetCbexportBatchJobConfigService service;

    public TargetCbexportBatchJobConfigController(TargetCbexportBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbexportBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbexportbatchjobconfig001")
    @Operation(summary = "Execute target_CbexportBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbexportBatchJobConfigService#executeTargetCbexportbatchjobconfig001 (Rule BR-TARGET_CBEXPORTBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbexportBatchJobConfigResponse> handleTargetCbexportbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbexportBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbexportbatchjobconfig/targetcbexportbatchjobconfig001 invoked");
        TargetCbexportBatchJobConfigResponse result = service.executeTargetCbexportbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
