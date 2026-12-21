package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCobil00cServiceRequest;
import com.client.core.dto.TargetCobil00cServiceResponse;
import com.client.core.service.TargetCobil00cServiceService;
import com.client.core.service.TargetCobil00cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCobil00cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cobil00cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cobil00cservice")
@Tag(name = "TargetCobil00cServiceController", description = "REST API Controller for target_Cobil00cService")
public class TargetCobil00cServiceController {

    private final TargetCobil00cServiceService service;

    public TargetCobil00cServiceController(TargetCobil00cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCobil00cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcobil00cservice001")
    @Operation(summary = "Execute target_Cobil00cService Transaction Processing", description = "Endpoint invoking TargetCobil00cServiceService#executeTargetCobil00cservice001 (Rule BR-TARGET_COBIL00CSERVICE-001)")
    public ResponseEntity<TargetCobil00cServiceResponse> handleTargetCobil00cservice001(@Valid @RequestBody(required = false) TargetCobil00cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cobil00cservice/targetcobil00cservice001 invoked");
        TargetCobil00cServiceResponse result = service.executeTargetCobil00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
