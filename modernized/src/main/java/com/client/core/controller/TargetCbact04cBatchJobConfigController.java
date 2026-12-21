package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbact04cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact04cBatchJobConfigResponse;
import com.client.core.service.TargetCbact04cBatchJobConfigService;
import com.client.core.service.TargetCbact04cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbact04cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbact04cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbact04cbatchjobconfig")
@Tag(name = "TargetCbact04cBatchJobConfigController", description = "REST API Controller for target_Cbact04cBatchJobConfig")
public class TargetCbact04cBatchJobConfigController {

    private final TargetCbact04cBatchJobConfigService service;

    public TargetCbact04cBatchJobConfigController(TargetCbact04cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbact04cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbact04cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbact04cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbact04cBatchJobConfigService#executeTargetCbact04cbatchjobconfig001 (Rule BR-TARGET_CBACT04CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbact04cBatchJobConfigResponse> handleTargetCbact04cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbact04cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbact04cbatchjobconfig/targetcbact04cbatchjobconfig001 invoked");
        TargetCbact04cBatchJobConfigResponse result = service.executeTargetCbact04cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
