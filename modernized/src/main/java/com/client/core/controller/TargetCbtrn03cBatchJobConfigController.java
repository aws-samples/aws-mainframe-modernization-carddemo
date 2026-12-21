package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbtrn03cBatchJobConfigRequest;
import com.client.core.dto.TargetCbtrn03cBatchJobConfigResponse;
import com.client.core.service.TargetCbtrn03cBatchJobConfigService;
import com.client.core.service.TargetCbtrn03cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbtrn03cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbtrn03cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbtrn03cbatchjobconfig")
@Tag(name = "TargetCbtrn03cBatchJobConfigController", description = "REST API Controller for target_Cbtrn03cBatchJobConfig")
public class TargetCbtrn03cBatchJobConfigController {

    private final TargetCbtrn03cBatchJobConfigService service;

    public TargetCbtrn03cBatchJobConfigController(TargetCbtrn03cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbtrn03cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbtrn03cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbtrn03cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbtrn03cBatchJobConfigService#executeTargetCbtrn03cbatchjobconfig001 (Rule BR-TARGET_CBTRN03CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbtrn03cBatchJobConfigResponse> handleTargetCbtrn03cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbtrn03cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbtrn03cbatchjobconfig/targetcbtrn03cbatchjobconfig001 invoked");
        TargetCbtrn03cBatchJobConfigResponse result = service.executeTargetCbtrn03cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
