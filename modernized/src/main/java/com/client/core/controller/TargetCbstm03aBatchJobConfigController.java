package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCbstm03aBatchJobConfigRequest;
import com.client.core.dto.TargetCbstm03aBatchJobConfigResponse;
import com.client.core.service.TargetCbstm03aBatchJobConfigService;
import com.client.core.service.TargetCbstm03aBatchJobConfigService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCbstm03aBatchJobConfigController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cbstm03aBatchJobConfig
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cbstm03abatchjobconfig")
@Tag(name = "TargetCbstm03aBatchJobConfigController", description = "REST API Controller for target_Cbstm03aBatchJobConfig")
public class TargetCbstm03aBatchJobConfigController {

    private final TargetCbstm03aBatchJobConfigService service;

    public TargetCbstm03aBatchJobConfigController(TargetCbstm03aBatchJobConfigService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCbstm03aBatchJobConfigService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcbstm03abatchjobconfig001")
    @Operation(summary = "Execute target_Cbstm03aBatchJobConfig Transaction Processing", description = "Endpoint invoking TargetCbstm03aBatchJobConfigService#executeTargetCbstm03abatchjobconfig001 (Rule BR-TARGET_CBSTM03ABATCHJOBCONFIG-001)")
    public ResponseEntity<TargetCbstm03aBatchJobConfigResponse> handleTargetCbstm03abatchjobconfig001(@Valid @RequestBody(required = false) TargetCbstm03aBatchJobConfigRequest request) {
        log.info("REST POST /api/v1/core/target_cbstm03abatchjobconfig/targetcbstm03abatchjobconfig001 invoked");
        TargetCbstm03aBatchJobConfigResponse result = service.executeTargetCbstm03abatchjobconfig001(request);
        return ResponseEntity.ok(result);
    }
}
