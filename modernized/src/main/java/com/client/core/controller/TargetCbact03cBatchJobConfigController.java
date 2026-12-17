package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbact03cBatchJobConfigRequest;
import com.client.core.dto.TargetCbact03cBatchJobConfigResponse;
import com.client.core.service.TargetCbact03cBatchJobConfigService;
import com.client.core.service.TargetCbact03cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbact03cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbact03cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbact03cbatchjobconfig")
@Tag(name = "TargetCbact03cBatchJobConfigController", description = "REST API Controller for target_Cbact03cBatchJobConfig")
public class TargetCbact03cBatchJobConfigController {

    private final TargetCbact03cBatchJobConfigService service;

    public TargetCbact03cBatchJobConfigController(TargetCbact03cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbact03cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbact03cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbact03cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbact03cBatchJobConfigService#executeTargetCbact03cbatchjobconfig001 (Rule BR-TARGET_CBACT03CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbact03cBatchJobConfigResponse> handleTargetCbact03cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbact03cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbact03cbatchjobconfig/targetcbact03cbatchjobconfig001 invoked");
        TargetCbact03cBatchJobConfigResponse result = service.executeTargetCbact03cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
