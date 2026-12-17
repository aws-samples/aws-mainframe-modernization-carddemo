package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCopaus2cServiceRequest;
import com.client.core.dto.TargetCopaus2cServiceResponse;
import com.client.core.service.TargetCopaus2cServiceService;
import com.client.core.service.TargetCopaus2cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCopaus2cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Copaus2cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_copaus2cservice")
@Tag(name = "TargetCopaus2cServiceController", description = "REST API Controller for target_Copaus2cService")
public class TargetCopaus2cServiceController {

    private final TargetCopaus2cServiceService service;

    public TargetCopaus2cServiceController(TargetCopaus2cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCopaus2cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcopaus2cservice001")
    @Operation(summary = "Execute target_Copaus2cService Transaction Processing", description = "Endpoint invoking TargetCopaus2cServiceService#executeTargetCopaus2cservice001 (Rule BR-TARGET_COPAUS2CSERVICE-001)")
    public ResponseEntity<TargetCopaus2cServiceResponse> handleTargetCopaus2cservice001(@Valid @RequestBody(required = false) TargetCopaus2cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_copaus2cservice/targetcopaus2cservice001 invoked");
        TargetCopaus2cServiceResponse result = service.executeTargetCopaus2cservice001(request);
        return ResponseEntity.ok(result);
    }
}
