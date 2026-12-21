package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbact01cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact01cBatchJobConfigResponse;
import com.client.core.service.TargetCbact01cBatchJobConfigService;
import com.client.core.service.TargetCbact01cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbact01cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbact01cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbact01cbatchjobconfig")
@Tag(name = "TargetCbact01cBatchJobConfigController", description = "REST API Controller for target_Cbact01cBatchJobConfig")
public class TargetCbact01cBatchJobConfigController {

    private final TargetCbact01cBatchJobConfigService service;

    public TargetCbact01cBatchJobConfigController(TargetCbact01cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbact01cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbact01cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbact01cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbact01cBatchJobConfigService#executeTargetCbact01cbatchjobconfig001 (Rule BR-TARGET_CBACT01CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbact01cBatchJobConfigResponse> handleTargetCbact01cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbact01cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbact01cbatchjobconfig/targetcbact01cbatchjobconfig001 invoked");
        TargetCbact01cBatchJobConfigResponse result = service.executeTargetCbact01cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
