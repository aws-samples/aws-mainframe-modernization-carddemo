package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCodate01serviceRequest;
import com.client.core.dto.TargetCodate01serviceResponse;
import com.client.core.service.TargetCodate01serviceService;
import com.client.core.service.TargetCodate01serviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCodate01serviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Codate01Service
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_codate01service")
@Tag(name = "TargetCodate01serviceController", description = "REST API Controller for target_Codate01Service")
public class TargetCodate01serviceController {

    private final TargetCodate01serviceService service;

    public TargetCodate01serviceController(TargetCodate01serviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCodate01serviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcodate01service001")
    @Operation(summary = "Execute target_Codate01Service Transaction Processing", description = "Endpoint invoking TargetCodate01serviceService#executeTargetCodate01service001 (Rule BR-TARGET_CODATE01SERVICE-001)")
    public ResponseEntity<TargetCodate01serviceResponse> handleTargetCodate01service001(@Valid @RequestBody(required = false) TargetCodate01serviceRequest request) {
        log.info("REST POST /api/v1/core/target_codate01service/targetcodate01service001 invoked");
        TargetCodate01serviceResponse result = service.executeTargetCodate01service001(request);
        return ResponseEntity.ok(result);
    }
}
