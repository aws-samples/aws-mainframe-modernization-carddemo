package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbstm03bBatchJobConfigRequest;
import com.client.core.dto.TargetCbstm03bBatchJobConfigResponse;
import com.client.core.service.TargetCbstm03bBatchJobConfigService;
import com.client.core.service.TargetCbstm03bBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbstm03bBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbstm03bBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbstm03bbatchjobconfig")
@Tag(name = "TargetCbstm03bBatchJobConfigController", description = "REST API Controller for target_Cbstm03bBatchJobConfig")
public class TargetCbstm03bBatchJobConfigController {

    private final TargetCbstm03bBatchJobConfigService service;

    public TargetCbstm03bBatchJobConfigController(TargetCbstm03bBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbstm03bBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbstm03bbatchjobconfig001")
    @Operation(summary = "Execute target_Cbstm03bBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbstm03bBatchJobConfigService#executeTargetCbstm03bbatchjobconfig001 (Rule BR-TARGET_CBSTM03BBATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbstm03bBatchJobConfigResponse> handleTargetCbstm03bbatchjobconfig001(@Valid @RequestBody(required = false) TargetCbstm03bBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbstm03bbatchjobconfig/targetcbstm03bbatchjobconfig001 invoked");
        TargetCbstm03bBatchJobConfigResponse result = service.executeTargetCbstm03bbatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
