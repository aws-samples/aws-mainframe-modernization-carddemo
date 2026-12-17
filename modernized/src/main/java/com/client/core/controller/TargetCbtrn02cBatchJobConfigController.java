package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbtrn02cBatchJobConfigRequest;
import com.client.core.dto.TargetCbtrn02cBatchJobConfigResponse;
import com.client.core.service.TargetCbtrn02cBatchJobConfigService;
import com.client.core.service.TargetCbtrn02cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbtrn02cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbtrn02cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbtrn02cbatchjobconfig")
@Tag(name = "TargetCbtrn02cBatchJobConfigController", description = "REST API Controller for target_Cbtrn02cBatchJobConfig")
public class TargetCbtrn02cBatchJobConfigController {

    private final TargetCbtrn02cBatchJobConfigService service;

    public TargetCbtrn02cBatchJobConfigController(TargetCbtrn02cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbtrn02cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbtrn02cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbtrn02cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbtrn02cBatchJobConfigService#executeTargetCbtrn02cbatchjobconfig001 (Rule BR-TARGET_CBTRN02CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbtrn02cBatchJobConfigResponse> handleTargetCbtrn02cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbtrn02cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbtrn02cbatchjobconfig/targetcbtrn02cbatchjobconfig001 invoked");
        TargetCbtrn02cBatchJobConfigResponse result = service.executeTargetCbtrn02cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
