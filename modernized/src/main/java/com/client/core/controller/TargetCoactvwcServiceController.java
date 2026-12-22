package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCoactvwcServiceRequest;
import com.client.core.dto.TargetCoactvwcServiceResponse;
import com.client.core.service.TargetCoactvwcServiceService;
import com.client.core.service.TargetCoactvwcServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCoactvwcServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CoactvwcService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_coactvwcservice")
@Tag(name = "TargetCoactvwcServiceController", description = "REST API Controller for target_CoactvwcService")
public class TargetCoactvwcServiceController {

    private final TargetCoactvwcServiceService service;

    public TargetCoactvwcServiceController(TargetCoactvwcServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCoactvwcServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcoactvwcservice001")
    @Operation(summary = "Execute target_CoactvwcService Transaction Processing", description = "Endpoint invoking TargetCoactvwcServiceService#executeTargetCoactvwcservice001 (Rule BR-TARGET_COACTVWCSERVICE-001)")
    public ResponseEntity<TargetCoactvwcServiceResponse> handleTargetCoactvwcservice001(@Valid @RequestBody(required = false) TargetCoactvwcServiceRequest request) {
        log.info("REST POST /api/v1/core/target_coactvwcservice/targetcoactvwcservice001 invoked");
        TargetCoactvwcServiceResponse result = service.executeTargetCoactvwcservice001(request);
        return ResponseEntity.ok(result);
    }
}
