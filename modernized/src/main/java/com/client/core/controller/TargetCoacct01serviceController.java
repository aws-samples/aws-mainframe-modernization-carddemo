package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCoacct01serviceRequest;
import com.client.core.dto.TargetCoacct01serviceResponse;
import com.client.core.service.TargetCoacct01serviceService;
import com.client.core.service.TargetCoacct01serviceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCoacct01serviceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Coacct01Service
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_coacct01service")
@Tag(name = "TargetCoacct01serviceController", description = "REST API Controller for target_Coacct01Service")
public class TargetCoacct01serviceController {

    private final TargetCoacct01serviceService service;

    public TargetCoacct01serviceController(TargetCoacct01serviceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCoacct01serviceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcoacct01service001")
    @Operation(summary = "Execute target_Coacct01Service Transaction Processing", description = "Endpoint invoking TargetCoacct01serviceService#executeTargetCoacct01service001 (Rule BR-TARGET_COACCT01SERVICE-001)")
    public ResponseEntity<TargetCoacct01serviceResponse> handleTargetCoacct01service001(@Valid @RequestBody(required = false) TargetCoacct01serviceRequest request) {
        log.info("REST POST /api/v1/core/target_coacct01service/targetcoacct01service001 invoked");
        TargetCoacct01serviceResponse result = service.executeTargetCoacct01service001(request);
        return ResponseEntity.ok(result);
    }
}
