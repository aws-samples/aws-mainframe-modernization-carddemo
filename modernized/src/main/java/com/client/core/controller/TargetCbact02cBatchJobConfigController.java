package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbact02cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact02cBatchJobConfigResponse;
import com.client.core.service.TargetCbact02cBatchJobConfigService;
import com.client.core.service.TargetCbact02cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbact02cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbact02cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbact02cbatchjobconfig")
@Tag(name = "TargetCbact02cBatchJobConfigController", description = "REST API Controller for target_Cbact02cBatchJobConfig")
public class TargetCbact02cBatchJobConfigController {

    private final TargetCbact02cBatchJobConfigService service;

    public TargetCbact02cBatchJobConfigController(TargetCbact02cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbact02cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbact02cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbact02cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbact02cBatchJobConfigService#executeTargetCbact02cbatchjobconfig001 (Rule BR-TARGET_CBACT02CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbact02cBatchJobConfigResponse> handleTargetCbact02cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbact02cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbact02cbatchjobconfig/targetcbact02cbatchjobconfig001 invoked");
        TargetCbact02cBatchJobConfigResponse result = service.executeTargetCbact02cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
