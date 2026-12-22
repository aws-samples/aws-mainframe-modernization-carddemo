package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCoadm01cServiceRequest;
import com.client.core.dto.TargetCoadm01cServiceResponse;
import com.client.core.service.TargetCoadm01cServiceService;
import com.client.core.service.TargetCoadm01cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCoadm01cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Coadm01cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_coadm01cservice")
@Tag(name = "TargetCoadm01cServiceController", description = "REST API Controller for target_Coadm01cService")
public class TargetCoadm01cServiceController {

    private final TargetCoadm01cServiceService service;

    public TargetCoadm01cServiceController(TargetCoadm01cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCoadm01cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcoadm01cservice001")
    @Operation(summary = "Execute target_Coadm01cService Transaction Processing", description = "Endpoint invoking TargetCoadm01cServiceService#executeTargetCoadm01cservice001 (Rule BR-TARGET_COADM01CSERVICE-001)")
    public ResponseEntity<TargetCoadm01cServiceResponse> handleTargetCoadm01cservice001(@Valid @RequestBody(required = false) TargetCoadm01cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_coadm01cservice/targetcoadm01cservice001 invoked");
        TargetCoadm01cServiceResponse result = service.executeTargetCoadm01cservice001(request);
        return ResponseEntity.ok(result);
    }
}
