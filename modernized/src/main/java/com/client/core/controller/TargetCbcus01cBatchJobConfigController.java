package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbcus01cBatchJobConfigRequest;
import com.client.core.dto.TargetCbcus01cBatchJobConfigResponse;
import com.client.core.service.TargetCbcus01cBatchJobConfigService;
import com.client.core.service.TargetCbcus01cBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbcus01cBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbcus01cBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbcus01cbatchjobconfig")
@Tag(name = "TargetCbcus01cBatchJobConfigController", description = "REST API Controller for target_Cbcus01cBatchJobConfig")
public class TargetCbcus01cBatchJobConfigController {

    private final TargetCbcus01cBatchJobConfigService service;

    public TargetCbcus01cBatchJobConfigController(TargetCbcus01cBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbcus01cBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbcus01cbatchjobconfig001")
    @Operation(summary = "Execute target_Cbcus01cBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbcus01cBatchJobConfigService#executeTargetCbcus01cbatchjobconfig001 (Rule BR-TARGET_CBCUS01CBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbcus01cBatchJobConfigResponse> handleTargetCbcus01cbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbcus01cBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbcus01cbatchjobconfig/targetcbcus01cbatchjobconfig001 invoked");
        TargetCbcus01cBatchJobConfigResponse result = service.executeTargetCbcus01cbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
