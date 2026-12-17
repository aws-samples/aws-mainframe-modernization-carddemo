package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCocrdupcServiceRequest;
import com.client.core.dto.TargetCocrdupcServiceResponse;
import com.client.core.service.TargetCocrdupcServiceService;
import com.client.core.service.TargetCocrdupcServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCocrdupcServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CocrdupcService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cocrdupcservice")
@Tag(name = "TargetCocrdupcServiceController", description = "REST API Controller for target_CocrdupcService")
public class TargetCocrdupcServiceController {

    private final TargetCocrdupcServiceService service;

    public TargetCocrdupcServiceController(TargetCocrdupcServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCocrdupcServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcocrdupcservice001")
    @Operation(summary = "Execute target_CocrdupcService Transaction Processing", description = "Endpoint invoking TargetCocrdupcServiceService#executeTargetCocrdupcservice001 (Rule BR-TARGET_COCRDUPCSERVICE-001)")
    public ResponseEntity<TargetCocrdupcServiceResponse> handleTargetCocrdupcservice001(@Valid @RequestBody(required = false) TargetCocrdupcServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cocrdupcservice/targetcocrdupcservice001 invoked");
        TargetCocrdupcServiceResponse result = service.executeTargetCocrdupcservice001(request);
        return ResponseEntity.ok(result);
    }
}
