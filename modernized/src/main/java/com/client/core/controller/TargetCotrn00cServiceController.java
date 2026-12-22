package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCotrn00cServiceRequest;
import com.client.core.dto.TargetCotrn00cServiceResponse;
import com.client.core.service.TargetCotrn00cServiceService;
import com.client.core.service.TargetCotrn00cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCotrn00cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cotrn00cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cotrn00cservice")
@Tag(name = "TargetCotrn00cServiceController", description = "REST API Controller for target_Cotrn00cService")
public class TargetCotrn00cServiceController {

    private final TargetCotrn00cServiceService service;

    public TargetCotrn00cServiceController(TargetCotrn00cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCotrn00cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcotrn00cservice001")
    @Operation(summary = "Execute target_Cotrn00cService Transaction Processing", description = "Endpoint invoking TargetCotrn00cServiceService#executeTargetCotrn00cservice001 (Rule BR-TARGET_COTRN00CSERVICE-001)")
    public ResponseEntity<TargetCotrn00cServiceResponse> handleTargetCotrn00cservice001(@Valid @RequestBody(required = false) TargetCotrn00cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cotrn00cservice/targetcotrn00cservice001 invoked");
        TargetCotrn00cServiceResponse result = service.executeTargetCotrn00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
