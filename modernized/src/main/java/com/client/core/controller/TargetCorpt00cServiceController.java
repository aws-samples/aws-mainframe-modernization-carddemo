package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCorpt00cServiceRequest;
import com.client.core.dto.TargetCorpt00cServiceResponse;
import com.client.core.service.TargetCorpt00cServiceService;
import com.client.core.service.TargetCorpt00cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCorpt00cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Corpt00cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_corpt00cservice")
@Tag(name = "TargetCorpt00cServiceController", description = "REST API Controller for target_Corpt00cService")
public class TargetCorpt00cServiceController {

    private final TargetCorpt00cServiceService service;

    public TargetCorpt00cServiceController(TargetCorpt00cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCorpt00cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcorpt00cservice001")
    @Operation(summary = "Execute target_Corpt00cService Transaction Processing", description = "Endpoint invoking TargetCorpt00cServiceService#executeTargetCorpt00cservice001 (Rule BR-TARGET_CORPT00CSERVICE-001)")
    public ResponseEntity<TargetCorpt00cServiceResponse> handleTargetCorpt00cservice001(@Valid @RequestBody(required = false) TargetCorpt00cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_corpt00cservice/targetcorpt00cservice001 invoked");
        TargetCorpt00cServiceResponse result = service.executeTargetCorpt00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
