package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCobtupdtServiceRequest;
import com.client.core.dto.TargetCobtupdtServiceResponse;
import com.client.core.service.TargetCobtupdtServiceService;
import com.client.core.service.TargetCobtupdtServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCobtupdtServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CobtupdtService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cobtupdtservice")
@Tag(name = "TargetCobtupdtServiceController", description = "REST API Controller for target_CobtupdtService")
public class TargetCobtupdtServiceController {

    private final TargetCobtupdtServiceService service;

    public TargetCobtupdtServiceController(TargetCobtupdtServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCobtupdtServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcobtupdtservice001")
    @Operation(summary = "Execute target_CobtupdtService Transaction Processing", description = "Endpoint invoking TargetCobtupdtServiceService#executeTargetCobtupdtservice001 (Rule BR-TARGET_COBTUPDTSERVICE-001)")
    public ResponseEntity<TargetCobtupdtServiceResponse> handleTargetCobtupdtservice001(@Valid @RequestBody(required = false) TargetCobtupdtServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cobtupdtservice/targetcobtupdtservice001 invoked");
        TargetCobtupdtServiceResponse result = service.executeTargetCobtupdtservice001(request);
        return ResponseEntity.ok(result);
    }
}
