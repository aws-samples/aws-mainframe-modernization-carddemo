package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbimportBatchJobConfigRequest;
import com.client.core.dto.TargetCbimportBatchJobConfigResponse;
import com.client.core.service.TargetCbimportBatchJobConfigService;
import com.client.core.service.TargetCbimportBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbimportBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CbimportBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbimportbatchjobconfig")
@Tag(name = "TargetCbimportBatchJobConfigController", description = "REST API Controller for target_CbimportBatchJobConfig")
public class TargetCbimportBatchJobConfigController {

    private final TargetCbimportBatchJobConfigService service;

    public TargetCbimportBatchJobConfigController(TargetCbimportBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbimportBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbimportbatchjobconfig001")
    @Operation(summary = "Execute target_CbimportBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbimportBatchJobConfigService#executeTargetCbimportbatchjobconfig001 (Rule BR-TARGET_CBIMPORTBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbimportBatchJobConfigResponse> handleTargetCbimportbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbimportBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbimportbatchjobconfig/targetcbimportbatchjobconfig001 invoked");
        TargetCbimportBatchJobConfigResponse result = service.executeTargetCbimportbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
