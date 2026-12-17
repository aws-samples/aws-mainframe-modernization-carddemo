package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetComen01cServiceRequest;
import com.client.core.dto.TargetComen01cServiceResponse;
import com.client.core.service.TargetComen01cServiceService;
import com.client.core.service.TargetComen01cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetComen01cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Comen01cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_comen01cservice")
@Tag(name = "TargetComen01cServiceController", description = "REST API Controller for target_Comen01cService")
public class TargetComen01cServiceController {

    private final TargetComen01cServiceService service;

    public TargetComen01cServiceController(TargetComen01cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetComen01cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcomen01cservice001")
    @Operation(summary = "Execute target_Comen01cService Transaction Processing", description = "Endpoint invoking TargetComen01cServiceService#executeTargetComen01cservice001 (Rule BR-TARGET_COMEN01CSERVICE-001)")
    public ResponseEntity<TargetComen01cServiceResponse> handleTargetComen01cservice001(@Valid @RequestBody(required = false) TargetComen01cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_comen01cservice/targetcomen01cservice001 invoked");
        TargetComen01cServiceResponse result = service.executeTargetComen01cservice001(request);
        return ResponseEntity.ok(result);
    }
}
