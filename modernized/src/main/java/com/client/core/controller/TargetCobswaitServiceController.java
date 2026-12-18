package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCobswaitServiceRequest;
import com.client.core.dto.TargetCobswaitServiceResponse;
import com.client.core.service.TargetCobswaitServiceService;
import com.client.core.service.TargetCobswaitServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCobswaitServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CobswaitService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cobswaitservice")
@Tag(name = "TargetCobswaitServiceController", description = "REST API Controller for target_CobswaitService")
public class TargetCobswaitServiceController {

    private final TargetCobswaitServiceService service;

    public TargetCobswaitServiceController(TargetCobswaitServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCobswaitServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcobswaitservice001")
    @Operation(summary = "Execute target_CobswaitService Transaction Processing", description = "Endpoint invoking TargetCobswaitServiceService#executeTargetCobswaitservice001 (Rule BR-TARGET_COBSWAITSERVICE-001)")
    public ResponseEntity<TargetCobswaitServiceResponse> handleTargetCobswaitservice001(@Valid @RequestBody(required = false) TargetCobswaitServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cobswaitservice/targetcobswaitservice001 invoked");
        TargetCobswaitServiceResponse result = service.executeTargetCobswaitservice001(request);
        return ResponseEntity.ok(result);
    }
}
