package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbtrn01cBatchJobConfigRequest;
import com.client.core.dto.TargetCbtrn01cBatchJobConfigResponse;
import com.client.core.service.TargetCbtrn01cBatchJobConfigService;
import com.client.core.service.TargetCbtrn01cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbtrn01cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbtrn01cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbtrn01cbatchjobconfig")
@Tag(name = "TargetCbtrn01cBatchJobConfigController", description = "REST API Controller for target_Cbtrn01cBatchJobConfig")
public class TargetCbtrn01cBatchJobConfigController {

    private final TargetCbtrn01cBatchJobConfigService service;

    public TargetCbtrn01cBatchJobConfigController(TargetCbtrn01cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbtrn01cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbtrn01cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbtrn01cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbtrn01cBatchJobConfigService#executeTargetCbtrn01cbatchjobconfig001 (Rule BR-TARGET_CBTRN01CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbtrn01cBatchJobConfigResponse> handleTargetCbtrn01cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbtrn01cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbtrn01cbatchjobconfig/targetcbtrn01cbatchjobconfig001 invoked");
        TargetCbtrn01cBatchJobConfigResponse result = service.executeTargetCbtrn01cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
