package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbpaup0cBatchJobConfigRequest;
import com.client.core.dto.TargetCbpaup0cBatchJobConfigResponse;
import com.client.core.service.TargetCbpaup0cBatchJobConfigService;
import com.client.core.service.TargetCbpaup0cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbpaup0cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbpaup0cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbpaup0cbatchjobconfig")
@Tag(name = "TargetCbpaup0cBatchJobConfigController", description = "REST API Controller for target_Cbpaup0cBatchJobConfig")
public class TargetCbpaup0cBatchJobConfigController {

    private final TargetCbpaup0cBatchJobConfigService service;

    public TargetCbpaup0cBatchJobConfigController(TargetCbpaup0cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbpaup0cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbpaup0cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbpaup0cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbpaup0cBatchJobConfigService#executeTargetCbpaup0cbatchjobconfig001 (Rule BR-TARGET_CBPAUP0CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbpaup0cBatchJobConfigResponse> handleTargetCbpaup0cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbpaup0cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbpaup0cbatchjobconfig/targetcbpaup0cbatchjobconfig001 invoked");
        TargetCbpaup0cBatchJobConfigResponse result = service.executeTargetCbpaup0cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
